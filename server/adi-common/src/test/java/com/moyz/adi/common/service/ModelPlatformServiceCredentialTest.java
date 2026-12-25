package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.dto.ModelPlatformSearchReq;
import com.moyz.adi.common.entity.ModelPlatform;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.ModelPlatformMapper;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.util.AesUtil;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Platform keys are stored encrypted (enc:v1: prefix) when written through the service.
 * Reads return them as plaintext; blank keys stay blank,
 * and historical plaintext rows keep working.
 */
class ModelPlatformServiceCredentialTest {

    private static final String AES_KEY = "0123456789abcdef";

    private ModelPlatformService service;
    private ModelPlatformMapper mapper;
    private String previousAesKey;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), ModelPlatform.class);
        previousAesKey = AesUtil.AES_KEY;
        AesUtil.AES_KEY = AES_KEY;
        service = new ModelPlatformService();
        mapper = mock(ModelPlatformMapper.class);
        ReflectionTestUtils.setField(service, "baseMapper", mapper);
        ReflectionTestUtils.setField(service, "entityClass", ModelPlatform.class);
        User admin = new User();
        admin.setId(1L);
        admin.setIsAdmin(true);
        ThreadContext.setCurrentUser(admin);
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any()))
                .thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
    }

    @AfterEach
    void tearDown() {
        ThreadContext.unload();
        AesUtil.AES_KEY = previousAesKey;
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void addOneStoresTheKeyEncryptedAndReturnsItDecrypted() {
        AtomicReference<String> written = stubInsertAndSelectOne();

        ModelPlatform saved = service.addOne(platform("openai", "sk-live-key"));

        assertTrue(written.get().startsWith(CredentialCipher.PREFIX));
        assertEquals("sk-live-key", AesUtil.decrypt(written.get().substring(CredentialCipher.PREFIX.length())));
        assertEquals("sk-live-key", saved.getApiKey());
    }

    @Test
    void addOneKeepsABlankKeyBlank() {
        AtomicReference<String> written = stubInsertAndSelectOne();

        service.addOne(platform("openai", ""));

        assertEquals("", written.get());
    }

    @Test
    void addOneDoesNotDoubleEncryptAValueAlreadyCarryingThePrefix() {
        String alreadyEncrypted = CredentialCipher.encryptIfNeeded("sk-live-key");
        AtomicReference<String> written = stubInsertAndSelectOne();

        service.addOne(platform("openai", alreadyEncrypted));

        assertEquals(alreadyEncrypted, written.get());
    }

    @Test
    void listAllReturnsPlaintextKeysAndKeepsHistoricalPlaintextReadable() {
        ModelPlatform encrypted = platform("openai", CredentialCipher.encryptIfNeeded("sk-live-key"));
        ModelPlatform historicalPlaintext = platform("dashscope", "sk-legacy-plain");
        when(mapper.selectList(any())).thenReturn(List.of(encrypted, historicalPlaintext));

        List<ModelPlatform> result = service.listAll();

        assertEquals("sk-live-key", result.get(0).getApiKey());
        assertEquals("sk-legacy-plain", result.get(1).getApiKey());
    }

    @Test
    void getByNameReturnsPlaintextKey() {
        when(mapper.selectOne(any())).thenReturn(platform("openai", CredentialCipher.encryptIfNeeded("sk-live-key")));

        assertEquals("sk-live-key", service.getByName("openai").getApiKey());
    }

    @Test
    void editStoresTheKeyEncryptedAndReturnsItDecrypted() {
        AtomicReference<ModelPlatform> stored = new AtomicReference<>(
                platform("openai", CredentialCipher.encryptIfNeeded("sk-old")));
        AtomicReference<String> written = new AtomicReference<>();
        when(mapper.selectOne(any())).thenAnswer(inv -> platform("openai", stored.get().getApiKey()));
        when(mapper.updateById(any(ModelPlatform.class))).thenAnswer(inv -> {
            ModelPlatform writtenEntity = inv.getArgument(0);
            written.set(writtenEntity.getApiKey());
            stored.set(platform("openai", writtenEntity.getApiKey()));
            return 1;
        });

        ModelPlatform updated = service.edit(platform("openai", "sk-new"));

        assertNotEquals("sk-new", written.get());
        assertEquals("sk-new", AesUtil.decrypt(written.get().substring(CredentialCipher.PREFIX.length())));
        assertEquals("sk-new", updated.getApiKey());
    }

    @Test
    void editRejectsABlankKeyOnARowThatFailsToDecrypt() {
        AtomicReference<ModelPlatform> stored = new AtomicReference<>(
                platform("openai", CredentialCipher.encryptIfNeeded("sk-old")));
        when(mapper.selectOne(any())).thenAnswer(inv -> stored.get());
        AesUtil.AES_KEY = "fedcba9876543210";

        assertThrows(BaseException.class, () -> service.edit(platform("openai", "")));
        verify(mapper, never()).updateById(any(ModelPlatform.class));
    }

    @Test
    void editRejectsANullKeyOnARowThatFailsToDecryptWithoutWipingTheStoredCiphertext() {
        when(mapper.selectOne(any())).thenReturn(platform("openai", CredentialCipher.encryptIfNeeded("sk-old")));
        AesUtil.AES_KEY = "fedcba9876543210";

        BaseException exception = assertThrows(BaseException.class, () -> service.edit(platform("openai", null)));

        assertEquals("A0085", exception.getCode());
        verify(mapper, never()).updateById(any(ModelPlatform.class));
    }

    @Test
    void searchReturnsPlaintextKeys() {
        Page<ModelPlatform> dbPage = new Page<>(1, 10);
        dbPage.setRecords(List.of(platform("openai", CredentialCipher.encryptIfNeeded("sk-live-key"))));
        when(mapper.selectPage(any(), any())).thenReturn(dbPage);

        Page<ModelPlatform> result = service.search(new ModelPlatformSearchReq(), 1, 10);

        assertEquals("sk-live-key", result.getRecords().get(0).getApiKey());
    }

    /**
     * Simulates a table whose row is absent before the insert:
     * the first selectOne (the existence check) sees nothing,
     * later ones read back what insert actually wrote.
     */
    private AtomicReference<String> stubInsertAndSelectOne() {
        AtomicReference<String> written = new AtomicReference<>();
        when(mapper.insert(any(ModelPlatform.class))).thenAnswer(inv -> {
            written.set(((ModelPlatform) inv.getArgument(0)).getApiKey());
            return 1;
        });
        when(mapper.selectOne(any())).thenReturn(null).thenAnswer(inv -> platform("openai", written.get()));
        return written;
    }

    private ModelPlatform platform(String name, String apiKey) {
        ModelPlatform platform = new ModelPlatform();
        platform.setId(1L);
        platform.setName(name);
        platform.setApiKey(apiKey);
        return platform;
    }
}
