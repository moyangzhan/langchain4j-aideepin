package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.entity.ModelPlatform;
import com.moyz.adi.common.mapper.ModelPlatformMapper;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.util.AesUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * When the AES key no longer matches stored credentials (typically after a key change),
 * reads degrade instead of throwing: the key is blanked, a transient flag marks the platform,
 * and historical plaintext rows keep working.
 */
class ModelPlatformServiceDecryptFailureTest {

    private static final String OLD_AES_KEY = "0123456789abcdef";
    private static final String NEW_AES_KEY = "fedcba9876543210";

    private ModelPlatformService service;
    private ModelPlatformMapper mapper;
    private String previousAesKey;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), ModelPlatform.class);
        previousAesKey = AesUtil.AES_KEY;
        AesUtil.AES_KEY = OLD_AES_KEY;
        service = new ModelPlatformService();
        mapper = mock(ModelPlatformMapper.class);
        ReflectionTestUtils.setField(service, "baseMapper", mapper);
        ReflectionTestUtils.setField(service, "entityClass", ModelPlatform.class);
    }

    @AfterEach
    void tearDown() {
        AesUtil.AES_KEY = previousAesKey;
    }

    @Test
    void listAllBlanksUndecryptableKeysAndFlagsThePlatform() {
        ModelPlatform encrypted = platform("openai", CredentialCipher.encryptIfNeeded("sk-live-key"));
        ModelPlatform historicalPlaintext = platform("dashscope", "sk-legacy-plain");
        when(mapper.selectList(any())).thenReturn(List.of(encrypted, historicalPlaintext));
        AesUtil.AES_KEY = NEW_AES_KEY;

        List<ModelPlatform> result = service.listAll();

        assertNull(result.get(0).getApiKey());
        assertTrue(result.get(0).getCredentialDecryptFailed());
        assertEquals("sk-legacy-plain", result.get(1).getApiKey());
        assertNull(result.get(1).getCredentialDecryptFailed());
    }

    @Test
    void getByNameBlanksUndecryptableKeyAndFlagsThePlatform() {
        when(mapper.selectOne(any())).thenReturn(platform("openai", CredentialCipher.encryptIfNeeded("sk-live-key")));
        AesUtil.AES_KEY = NEW_AES_KEY;

        ModelPlatform result = service.getByName("openai");

        assertNull(result.getApiKey());
        assertTrue(result.getCredentialDecryptFailed());
    }

    @Test
    void keysEncryptedUnderTheActiveKeyStillDecrypt() {
        when(mapper.selectOne(any())).thenReturn(platform("openai", CredentialCipher.encryptIfNeeded("sk-live-key")));

        ModelPlatform result = service.getByName("openai");

        assertEquals("sk-live-key", result.getApiKey());
        assertNull(result.getCredentialDecryptFailed());
    }

    private ModelPlatform platform(String name, String apiKey) {
        ModelPlatform platform = new ModelPlatform();
        platform.setId(1L);
        platform.setName(name);
        platform.setApiKey(apiKey);
        platform.setIsDeleted(false);
        return platform;
    }
}
