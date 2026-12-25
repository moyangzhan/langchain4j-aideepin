package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.AbstractWrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.dto.SysConfigDto;
import com.moyz.adi.common.dto.SysConfigEditDto;
import com.moyz.adi.common.dto.SysConfigSearchReq;
import com.moyz.adi.common.entity.SysConfig;
import com.moyz.adi.common.enums.SysLogScene;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.file.AliyunOssFileHelper;
import com.moyz.adi.common.mapper.SysConfigMapper;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.util.AesUtil;
import com.moyz.adi.common.util.LocalCache;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * The two credential rows of adi_sys_config (Aliyun OSS,
 * Google search) are encrypted on save and decrypted wherever they leave the service,
 * including both cache-fill branches; every other row passes through untouched,
 * and historical plaintext stays readable.
 */
class SysConfigServiceCredentialTest {

    private static final String AES_KEY = "0123456789abcdef";
    private static final String OSS_KEY = AdiConstant.SysConfigKey.STORAGE_LOCATION_ALI_OSS;
    private static final String GOOGLE_KEY = AdiConstant.SysConfigKey.GOOGLE_SETTING;
    private static final String DEFAULT_LOCALE = AdiConstant.SysConfigKey.DEFAULT_LOCALE;
    private static final String RATE_LIMIT_JSON = "{\"times\":24,\"minutes\":3}";

    private SysConfigService service;
    private SysConfigMapper mapper;
    private SysLogService sysLogService;
    private String previousAesKey;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), SysConfig.class);
        previousAesKey = AesUtil.AES_KEY;
        AesUtil.AES_KEY = AES_KEY;
        LocalCache.CONFIGS.clear();
        service = new SysConfigService();
        mapper = mock(SysConfigMapper.class);
        ReflectionTestUtils.setField(service, "baseMapper", mapper);
        ReflectionTestUtils.setField(service, "entityClass", SysConfig.class);
        sysLogService = mock(SysLogService.class);
        ReflectionTestUtils.setField(service, "sysLogService", sysLogService);
        ReflectionTestUtils.setField(service, "aliyunOssFileHelper", mock(AliyunOssFileHelper.class));
        when(mapper.updateById(any(SysConfig.class))).thenReturn(1);
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any()))
                .thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
    }

    @AfterEach
    void tearDown() {
        LocalCache.CONFIGS.clear();
        LocalCache.TEXT_RATE_LIMIT_CONFIG = null;
        LocalCache.IMAGE_RATE_LIMIT_CONFIG = null;
        AesUtil.AES_KEY = previousAesKey;
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void firstLoadDecryptsCredentialRowsIntoTheCache() {
        stubDb(rows(
                List.of(
                        row(OSS_KEY, encrypted("oss-json")),
                        row(GOOGLE_KEY, encrypted("google-json")),
                        row("default_locale", "zh-CN")),
                rateLimitRows()));

        service.loadAndCache();

        assertEquals("oss-json", LocalCache.CONFIGS.get(OSS_KEY));
        assertEquals("google-json", LocalCache.CONFIGS.get(GOOGLE_KEY));
        assertEquals("zh-CN", LocalCache.CONFIGS.get("default_locale"));
    }

    @Test
    void incrementalLoadDecryptsUpdatedCredentialRowsToo() {
        LocalCache.CONFIGS.put(OSS_KEY, "stale-oss-json");
        stubDb(rows(
                List.of(
                        row(OSS_KEY, encrypted("new-oss-json")),
                        row(GOOGLE_KEY, encrypted("google-json"))),
                rateLimitRows()));

        service.loadAndCache();

        assertEquals("new-oss-json", LocalCache.CONFIGS.get(OSS_KEY));
        assertEquals("google-json", LocalCache.CONFIGS.get(GOOGLE_KEY));
    }

    @Test
    void historicalPlaintextCredentialRowStaysReadable() {
        stubDb(rows(
                List.of(
                        row(OSS_KEY, "plain-oss-json"),
                        row(GOOGLE_KEY, encrypted("google-json"))),
                rateLimitRows()));

        service.loadAndCache();

        assertEquals("plain-oss-json", LocalCache.CONFIGS.get(OSS_KEY));
    }

    @Test
    void editEncryptsTheCredentialRowButLeavesOtherRowsRaw() {
        when(mapper.selectOne(any())).thenReturn(row(OSS_KEY, encrypted("old-oss-json")));
        stubDb(rows(List.of(row(OSS_KEY, encrypted("old-oss-json"))), rateLimitRows()));

        service.edit(editDto(OSS_KEY, "new-oss-json"));

        ArgumentCaptor<SysConfig> captor = ArgumentCaptor.forClass(SysConfig.class);
        verify(mapper).updateById(captor.capture());
        String written = captor.getValue().getValue();
        assertNotEquals("new-oss-json", written);
        assertEquals("new-oss-json", AesUtil.decrypt(written.substring(CredentialCipher.PREFIX.length())));

        service.edit(editDto("default_locale", "zh-CN"));

        verify(mapper, times(2)).updateById(captor.capture());
        assertEquals("zh-CN", captor.getValue().getValue());
    }

    @Test
    void editWritesASysLogRowWithStoredBeforeAndAfter() {
        String oldStored = encrypted("old-oss-json");
        when(mapper.selectOne(any())).thenReturn(row(OSS_KEY, oldStored));
        stubDb(rows(List.of(row(OSS_KEY, oldStored)), rateLimitRows()));

        service.edit(editDto(OSS_KEY, "new-oss-json"));

        verify(sysLogService).recordForCurrentUser(
                eq(SysLogScene.OSS_ALI), eq(oldStored), eq(encrypted("new-oss-json")), any(), anyInt());
    }

    @Test
    void editWritesASysLogRowForAPlainConfigToo() {
        when(mapper.selectOne(any())).thenReturn(row(DEFAULT_LOCALE, "zh-CN"));
        stubDb(rows(List.of(row(DEFAULT_LOCALE, "en-US")), rateLimitRows()));

        service.edit(editDto(DEFAULT_LOCALE, "en-US"));

        verify(sysLogService).recordForCurrentUser(
                eq(SysLogScene.DEFAULT_LOCALE), eq("zh-CN"), eq("en-US"), any(), anyInt());
    }

    @Test
    void editFallsBackToTheDefaultSceneForAnUnknownConfig() {
        when(mapper.selectOne(any())).thenReturn(row("not_a_known_config", "old"));
        stubDb(rows(List.of(row("not_a_known_config", "new")), rateLimitRows()));

        service.edit(editDto("not_a_known_config", "new"));

        verify(sysLogService).recordForCurrentUser(
                eq(SysLogScene.DEFAULT_SCENE), eq("old"), eq("new"), eq("config: not_a_known_config"), anyInt());
    }

    @Test
    void editRejectsABlankValueOnAnUndecryptableCredentialRow() {
        when(mapper.selectOne(any())).thenReturn(row(OSS_KEY, encrypted("old-oss-json")));
        AesUtil.AES_KEY = "fedcba9876543210";

        BaseException exception = assertThrows(BaseException.class, () -> service.edit(editDto(OSS_KEY, "")));

        assertEquals("A0085", exception.getCode());
        verify(mapper, never()).updateById(any(SysConfig.class));
    }

    @Test
    void getRawByKeyDecryptsCredentialRowsOnly() {
        stubSelectOneByRowName();

        assertEquals("oss-json", service.getRawByKey(OSS_KEY));
        assertEquals("zh-CN", service.getRawByKey("default_locale"));
    }

    @Test
    void searchDecryptsCredentialRows() {
        Page<SysConfig> dbPage = new Page<>(1, 10);
        dbPage.setRecords(List.of(row(OSS_KEY, encrypted("oss-json")), row("default_locale", "zh-CN")));
        when(mapper.selectPage(any(), any())).thenReturn(dbPage);

        Page<SysConfigDto> result = service.search(new SysConfigSearchReq(), 1, 10);

        assertEquals("oss-json", result.getRecords().get(0).getValue());
        assertEquals("zh-CN", result.getRecords().get(1).getValue());
    }

    @Test
    void reSavingAnAlreadyEncryptedValueDoesNotEncryptItTwice() {
        String alreadyEncrypted = encrypted("oss-json");
        when(mapper.selectOne(any())).thenReturn(row(OSS_KEY, alreadyEncrypted));
        stubDb(rows(List.of(row(OSS_KEY, alreadyEncrypted)), rateLimitRows()));

        service.edit(editDto(OSS_KEY, alreadyEncrypted));

        ArgumentCaptor<SysConfig> captor = ArgumentCaptor.forClass(SysConfig.class);
        verify(mapper).updateById(captor.capture());
        assertEquals(alreadyEncrypted, captor.getValue().getValue());
        assertTrue(captor.getValue().getValue().startsWith(CredentialCipher.PREFIX));
        assertEquals(1, countPrefix(captor.getValue().getValue()));
    }

    private int countPrefix(String value) {
        int count = 0;
        for (int i = value.indexOf(CredentialCipher.PREFIX); i >= 0; i = value.indexOf(CredentialCipher.PREFIX, i + 1)) {
            count++;
        }
        return count;
    }

    private void stubDb(List<SysConfig> rows) {
        when(mapper.selectList(any())).thenReturn(rows);
    }

    private void stubSelectOneByRowName() {
        org.mockito.stubbing.Answer<SysConfig> byName = inv -> {
            AbstractWrapper<?, ?, ?> wrapper = inv.getArgument(0);
            wrapper.getSqlSegment();
            if (wrapper.getParamNameValuePairs().containsValue(OSS_KEY)) {
                return row(OSS_KEY, encrypted("oss-json"));
            }
            return row("default_locale", "zh-CN");
        };
        when(mapper.selectOne(any())).thenAnswer(byName);
        when(mapper.selectOne(any(), org.mockito.ArgumentMatchers.anyBoolean())).thenAnswer(byName);
    }

    private SysConfigEditDto editDto(String name, String value) {
        SysConfigEditDto dto = new SysConfigEditDto();
        dto.setName(name);
        dto.setValue(value);
        return dto;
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
