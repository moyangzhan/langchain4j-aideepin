package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.entity.SysConfig;
import com.moyz.adi.common.file.AliyunOssFileHelper;
import com.moyz.adi.common.mapper.SysConfigMapper;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.util.AesUtil;
import com.moyz.adi.common.util.LocalCache;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * When the AES key no longer matches the encrypted sys_config credential rows,
 * reads degrade instead of throwing: the failing rows enter the cache blank,
 * and the invalid-row probe names only the rows whose prefix-carrying value fails to decrypt.
 */
class SysConfigServiceDecryptFailureTest {

    private static final String OLD_AES_KEY = "0123456789abcdef";
    private static final String NEW_AES_KEY = "fedcba9876543210";
    private static final String OSS_KEY = AdiConstant.SysConfigKey.STORAGE_LOCATION_ALI_OSS;
    private static final String GOOGLE_KEY = AdiConstant.SysConfigKey.GOOGLE_SETTING;
    private static final String RATE_LIMIT_JSON = "{\"times\":24,\"minutes\":3}";

    private SysConfigService service;
    private SysConfigMapper mapper;
    private String previousAesKey;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), SysConfig.class);
        previousAesKey = AesUtil.AES_KEY;
        AesUtil.AES_KEY = OLD_AES_KEY;
        LocalCache.CONFIGS.clear();
        service = new SysConfigService();
        mapper = mock(SysConfigMapper.class);
        ReflectionTestUtils.setField(service, "baseMapper", mapper);
        ReflectionTestUtils.setField(service, "entityClass", SysConfig.class);
        ReflectionTestUtils.setField(service, "aliyunOssFileHelper", mock(AliyunOssFileHelper.class));
    }

    @AfterEach
    void tearDown() {
        LocalCache.CONFIGS.clear();
        LocalCache.TEXT_RATE_LIMIT_CONFIG = null;
        LocalCache.IMAGE_RATE_LIMIT_CONFIG = null;
        AesUtil.AES_KEY = previousAesKey;
    }

    @Test
    void loadAndCacheBlanksUndecryptableRowsAndKeepsTheRest() {
        stubDb(rows(
                List.of(
                        row(OSS_KEY, encrypted("oss-json")),
                        row(GOOGLE_KEY, "plain-google-json"),
                        row("default_locale", "zh-CN")),
                rateLimitRows()));
        AesUtil.AES_KEY = NEW_AES_KEY;

        service.loadAndCache();

        assertEquals("", LocalCache.CONFIGS.get(OSS_KEY));
        assertEquals("plain-google-json", LocalCache.CONFIGS.get(GOOGLE_KEY));
        assertEquals("zh-CN", LocalCache.CONFIGS.get("default_locale"));
    }

    @Test
    void invalidRowProbeNamesOnlyUndecryptableRows() {
        String ossEncrypted = encrypted("oss-json");
        stubDb(rows(
                List.of(
                        row(OSS_KEY, ossEncrypted),
                        row(GOOGLE_KEY, "plain-google-json")),
                rateLimitRows()));
        stubSelectOneByRowName(ossEncrypted);
        AesUtil.AES_KEY = NEW_AES_KEY;

        assertEquals(List.of(OSS_KEY), service.listInvalidEncryptedKeys());
    }

    @Test
    void invalidRowProbeIgnoresUnconfiguredAndHealthyRows() {
        AesUtil.AES_KEY = NEW_AES_KEY;
        String googleEncrypted = encrypted("google-json");
        stubDb(rows(
                List.of(
                        row(GOOGLE_KEY, googleEncrypted)),
                rateLimitRows()));
        stubSelectOneByRowName(googleEncrypted);

        assertTrue(service.listInvalidEncryptedKeys().isEmpty());
    }

    /**
     * The probe reads each row by name, which reaches the mapper as selectOne;
     * answer with the matching row so the probe sees real stored values.
     */
    private void stubSelectOneByRowName(String ossValue) {
        org.mockito.stubbing.Answer<SysConfig> byName = inv -> {
            com.baomidou.mybatisplus.core.conditions.AbstractWrapper<?, ?, ?> wrapper = inv.getArgument(0);
            wrapper.getSqlSegment();
            if (wrapper.getParamNameValuePairs().containsValue(OSS_KEY)) {
                return row(OSS_KEY, ossValue);
            }
            if (wrapper.getParamNameValuePairs().containsValue(GOOGLE_KEY)) {
                return row(GOOGLE_KEY, "plain-google-json");
            }
            return null;
        };
        when(mapper.selectOne(any())).thenAnswer(byName);
        when(mapper.selectOne(any(), org.mockito.ArgumentMatchers.anyBoolean())).thenAnswer(byName);
    }

    private void stubDb(List<SysConfig> rows) {
        when(mapper.selectList(any())).thenReturn(rows);
    }

    private SysConfig row(String name, String value) {
        SysConfig config = new SysConfig();
        config.setId(1L);
        config.setName(name);
        config.setValue(value);
        config.setIsDeleted(false);
        return config;
    }

    private String encrypted(String plaintext) {
        return CredentialCipher.PREFIX + AesUtil.encrypt(plaintext);
    }

    private List<SysConfig> rateLimitRows() {
        List<SysConfig> rows = new ArrayList<>();
        rows.add(row(AdiConstant.SysConfigKey.REQUEST_TEXT_RATE_LIMIT, RATE_LIMIT_JSON));
        rows.add(row(AdiConstant.SysConfigKey.REQUEST_IMAGE_RATE_LIMIT, RATE_LIMIT_JSON));
        return rows;
    }

    private List<SysConfig> rows(List<SysConfig> fixedRows, List<SysConfig>... moreRowLists) {
        List<SysConfig> all = new ArrayList<>(fixedRows);
        for (List<SysConfig> part : moreRowLists) {
            all.addAll(part);
        }
        return all;
    }
}
