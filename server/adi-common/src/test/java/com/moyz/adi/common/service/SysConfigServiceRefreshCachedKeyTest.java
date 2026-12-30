package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.entity.SysConfig;
import com.moyz.adi.common.file.AliyunOssFileHelper;
import com.moyz.adi.common.mapper.SysConfigMapper;
import com.moyz.adi.common.util.LocalCache;
import com.moyz.adi.common.vo.RequestRateLimit;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * refreshCachedKey re-reads one key from the database, updating the cached entry or
 * removing it when the row is gone, and rebuilds the derived caches exactly like a full load.
 */
class SysConfigServiceRefreshCachedKeyTest {

    private static final String LOCALE_KEY = AdiConstant.SysConfigKey.DEFAULT_LOCALE;
    private static final String RATE_LIMIT_JSON = "{\"times\":24,\"minutes\":3}";

    private SysConfigService service;
    private SysConfigMapper mapper;
    private AliyunOssFileHelper aliyunOssFileHelper;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), SysConfig.class);
        LocalCache.CONFIGS.clear();
        LocalCache.CONFIGS.put(AdiConstant.SysConfigKey.REQUEST_TEXT_RATE_LIMIT, RATE_LIMIT_JSON);
        LocalCache.CONFIGS.put(AdiConstant.SysConfigKey.REQUEST_IMAGE_RATE_LIMIT, RATE_LIMIT_JSON);
        service = new SysConfigService();
        mapper = mock(SysConfigMapper.class);
        ReflectionTestUtils.setField(service, "baseMapper", mapper);
        ReflectionTestUtils.setField(service, "entityClass", SysConfig.class);
        aliyunOssFileHelper = mock(AliyunOssFileHelper.class);
        ReflectionTestUtils.setField(service, "aliyunOssFileHelper", aliyunOssFileHelper);
    }

    @AfterEach
    void tearDown() {
        LocalCache.CONFIGS.clear();
        LocalCache.TEXT_RATE_LIMIT_CONFIG = null;
        LocalCache.IMAGE_RATE_LIMIT_CONFIG = null;
    }

    @Test
    void updatesTheCachedEntryFromTheDatabase() {
        LocalCache.CONFIGS.put(LOCALE_KEY, "stale");
        stubSelectOne(row(LOCALE_KEY, "fresh"));

        service.refreshCachedKey(LOCALE_KEY);

        assertEquals("fresh", LocalCache.CONFIGS.get(LOCALE_KEY));
    }

    @Test
    void addsTheCachedEntryWhenTheKeyIsNotCachedYet() {
        stubSelectOne(row(LOCALE_KEY, "fresh"));

        service.refreshCachedKey(LOCALE_KEY);

        assertEquals("fresh", LocalCache.CONFIGS.get(LOCALE_KEY));
    }

    @Test
    void removesTheCachedEntryWhenTheRowIsGone() {
        LocalCache.CONFIGS.put(LOCALE_KEY, "stale");
        stubSelectOne(null);

        service.refreshCachedKey(LOCALE_KEY);

        assertFalse(LocalCache.CONFIGS.containsKey(LOCALE_KEY));
    }

    @Test
    void rebuildsTheTextRateLimitConfigForItsKey() {
        stubSelectOne(row(AdiConstant.SysConfigKey.REQUEST_TEXT_RATE_LIMIT, "{\"times\":5,\"minutes\":1}"));

        service.refreshCachedKey(AdiConstant.SysConfigKey.REQUEST_TEXT_RATE_LIMIT);

        assertEquals(5, LocalCache.TEXT_RATE_LIMIT_CONFIG.getTimes());
        assertEquals(RequestRateLimit.TYPE_TEXT, LocalCache.TEXT_RATE_LIMIT_CONFIG.getType());
    }

    @Test
    void refreshRebuildsTheDerivedCaches() {
        stubSelectOne(row(LOCALE_KEY, "fresh"));

        service.refreshCachedKey(LOCALE_KEY);

        assertEquals(RATE_LIMIT_JSON, LocalCache.CONFIGS.get(AdiConstant.SysConfigKey.REQUEST_TEXT_RATE_LIMIT));
        assertEquals(24, LocalCache.TEXT_RATE_LIMIT_CONFIG.getTimes());
        verify(aliyunOssFileHelper).reload();
    }

    private void stubSelectOne(SysConfig row) {
        when(mapper.selectOne(any())).thenReturn(row);
        when(mapper.selectOne(any(), anyBoolean())).thenReturn(row);
    }

    private SysConfig row(String name, String value) {
        SysConfig config = new SysConfig();
        config.setId(1L);
        config.setName(name);
        config.setValue(value);
        config.setIsDeleted(false);
        return config;
    }
}
