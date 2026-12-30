package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.cosntant.RedisKeyConstant;
import com.moyz.adi.common.dto.SysConfigEditDto;
import com.moyz.adi.common.entity.SysConfig;
import com.moyz.adi.common.file.AliyunOssFileHelper;
import com.moyz.adi.common.mapper.SysConfigMapper;
import com.moyz.adi.common.util.LocalCache;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.data.redis.RedisConnectionFailureException;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.test.util.ReflectionTestUtils;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * A successful edit or soft delete refreshes the cache and publishes the key on config:changed.
 * A failed update or an unavailable Redis never blocks the save.
 */
class SysConfigServicePublishTest {

    private static final String INSTANCE_UUID = "019a0000000000000000000000000000";
    private static final String LOCALE_KEY = AdiConstant.SysConfigKey.DEFAULT_LOCALE;
    private static final String RATE_LIMIT_JSON = "{\"times\":24,\"minutes\":3}";

    private SysConfigService service;
    private SysConfigMapper mapper;
    private SysLogService sysLogService;
    private StringRedisTemplate stringRedisTemplate;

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
        sysLogService = mock(SysLogService.class);
        ReflectionTestUtils.setField(service, "sysLogService", sysLogService);
        ReflectionTestUtils.setField(service, "aliyunOssFileHelper", mock(AliyunOssFileHelper.class));
        stringRedisTemplate = mock(StringRedisTemplate.class);
        ReflectionTestUtils.setField(service, "stringRedisTemplate", stringRedisTemplate);
        LocalCache.INSTANCE_UUID = INSTANCE_UUID;
        when(mapper.updateById(any(SysConfig.class))).thenReturn(1);
    }

    @AfterEach
    void tearDown() {
        LocalCache.CONFIGS.clear();
        LocalCache.TEXT_RATE_LIMIT_CONFIG = null;
        LocalCache.IMAGE_RATE_LIMIT_CONFIG = null;
        LocalCache.INSTANCE_UUID = null;
    }

    @Test
    void editPublishesTheChangedKeyWithTheInstanceUuid() {
        when(mapper.selectOne(any())).thenReturn(row(LOCALE_KEY, "en-US"));
        when(mapper.selectOne(any(), anyBoolean())).thenReturn(row(LOCALE_KEY, "en-US"));

        service.edit(editDto(LOCALE_KEY, "en-US"));

        assertEquals("en-US", LocalCache.CONFIGS.get(LOCALE_KEY));
        verify(stringRedisTemplate).convertAndSend(
                eq(RedisKeyConstant.SYS_CONFIG_CHANGED_CHANNEL),
                eq("config:" + LOCALE_KEY + "|" + INSTANCE_UUID));
    }

    @Test
    void editDoesNotPublishWhenTheUpdateFails() {
        when(mapper.updateById(any(SysConfig.class))).thenReturn(0);
        when(mapper.selectOne(any())).thenReturn(row(LOCALE_KEY, "zh-CN"));

        assertEquals(0, service.edit(editDto(LOCALE_KEY, "en-US")));

        assertFalse(LocalCache.CONFIGS.containsKey(LOCALE_KEY));
        verify(stringRedisTemplate, never()).convertAndSend(anyString(), any());
    }

    @Test
    void softDeletePublishesTheDeletedKey() {
        LocalCache.CONFIGS.put(LOCALE_KEY, "zh-CN");
        when(mapper.selectById(1L)).thenReturn(row(LOCALE_KEY, "zh-CN"));
        when(mapper.selectOne(any())).thenReturn(null);
        when(mapper.selectOne(any(), anyBoolean())).thenReturn(null);

        assertTrue(service.softDelete(1L));

        assertFalse(LocalCache.CONFIGS.containsKey(LOCALE_KEY));
        verify(stringRedisTemplate).convertAndSend(
                eq(RedisKeyConstant.SYS_CONFIG_CHANGED_CHANNEL),
                eq("config:" + LOCALE_KEY + "|" + INSTANCE_UUID));
    }

    @Test
    void softDeleteDoesNotPublishWhenTheUpdateFails() {
        LocalCache.CONFIGS.put(LOCALE_KEY, "zh-CN");
        when(mapper.updateById(any(SysConfig.class))).thenReturn(0);
        when(mapper.selectById(1L)).thenReturn(row(LOCALE_KEY, "zh-CN"));

        assertFalse(service.softDelete(1L));

        assertEquals("zh-CN", LocalCache.CONFIGS.get(LOCALE_KEY));
        verify(stringRedisTemplate, never()).convertAndSend(anyString(), any());
    }

    @Test
    void aRedisOutageDoesNotFailTheSave() {
        when(mapper.selectOne(any())).thenReturn(row(LOCALE_KEY, "en-US"));
        when(mapper.selectOne(any(), anyBoolean())).thenReturn(row(LOCALE_KEY, "en-US"));
        doThrow(new RedisConnectionFailureException("redis down"))
                .when(stringRedisTemplate).convertAndSend(anyString(), any());

        assertEquals(1, service.edit(editDto(LOCALE_KEY, "en-US")));

        assertEquals("en-US", LocalCache.CONFIGS.get(LOCALE_KEY));
    }

    @Test
    void refreshAndNotifyRefreshesTheCacheThenPublishes() {
        LocalCache.CONFIGS.put(LOCALE_KEY, "stale");
        when(mapper.selectOne(any())).thenReturn(row(LOCALE_KEY, "fresh"));
        when(mapper.selectOne(any(), anyBoolean())).thenReturn(row(LOCALE_KEY, "fresh"));

        service.refreshAndNotify(LOCALE_KEY);

        assertEquals("fresh", LocalCache.CONFIGS.get(LOCALE_KEY));
        verify(stringRedisTemplate).convertAndSend(
                eq(RedisKeyConstant.SYS_CONFIG_CHANGED_CHANNEL),
                eq("config:" + LOCALE_KEY + "|" + INSTANCE_UUID));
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
}
