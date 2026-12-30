package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.dto.SysConfigEditDto;
import com.moyz.adi.common.entity.SysConfig;
import com.moyz.adi.common.enums.SysLogScene;
import com.moyz.adi.common.file.AliyunOssFileHelper;
import com.moyz.adi.common.mapper.SysConfigMapper;
import com.moyz.adi.common.util.LocalCache;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.stubbing.Answer;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Covers saving the model output URL fetch policy through the generic edit.
 * The dedicated log scene records the stored old and new values.
 * The instance cache picks up the new value.
 */
class SysConfigServiceModelOutputUrlAclTest {

    private static final String ACL_KEY = AdiConstant.SysConfigKey.MODEL_OUTPUT_URL_ACL;

    private static final String OLD_JSON = "{\"acl_request_scope\":\"public\"}";

    private static final String NEW_JSON = "{\"acl_request_scope\":\"all\"}";

    private static final String RATE_LIMIT_JSON = "{\"times\":24,\"minutes\":3}";

    private SysConfigService service;

    private SysConfigMapper mapper;

    private SysLogService sysLogService;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(
                new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), SysConfig.class);
        LocalCache.CONFIGS.clear();
        LocalCache.CONFIGS.put(AdiConstant.SysConfigKey.REQUEST_TEXT_RATE_LIMIT, RATE_LIMIT_JSON);
        LocalCache.CONFIGS.put(AdiConstant.SysConfigKey.REQUEST_IMAGE_RATE_LIMIT, RATE_LIMIT_JSON);
        service = new SysConfigService();
        mapper = mock(SysConfigMapper.class);
        ReflectionTestUtils.setField(service, "baseMapper", mapper);
        ReflectionTestUtils.setField(service, "entityClass", SysConfig.class);
        sysLogService = mock(SysLogService.class);
        ReflectionTestUtils.setField(service, "sysLogService", sysLogService);
        ReflectionTestUtils.setField(service, "aliyunOssFileHelper",
                mock(AliyunOssFileHelper.class));
        ReflectionTestUtils.setField(service, "stringRedisTemplate",
                mock(StringRedisTemplate.class));
        when(mapper.updateById(any(SysConfig.class))).thenReturn(1);
    }

    @AfterEach
    void tearDown() {
        LocalCache.CONFIGS.clear();
        LocalCache.TEXT_RATE_LIMIT_CONFIG = null;
        LocalCache.IMAGE_RATE_LIMIT_CONFIG = null;
    }

    @Test
    void editRecordsTheDedicatedSceneWithStoredOldAndNewValues() {
        AtomicInteger dbRead = new AtomicInteger();
        Answer<SysConfig> readBack = inv -> dbRead.incrementAndGet() == 1
                ? row(ACL_KEY, OLD_JSON)
                : row(ACL_KEY, NEW_JSON);
        when(mapper.selectOne(any())).thenAnswer(readBack);
        when(mapper.selectOne(any(), anyBoolean())).thenAnswer(readBack);

        service.edit(editDto(NEW_JSON));

        verify(sysLogService).recordForCurrentUser(eq(SysLogScene.MODEL_OUTPUT_URL_ACL),
                eq(OLD_JSON), eq(NEW_JSON), isNull(), anyInt());
        assertEquals(NEW_JSON, LocalCache.CONFIGS.get(ACL_KEY));
    }

    private SysConfigEditDto editDto(String value) {
        SysConfigEditDto dto = new SysConfigEditDto();
        dto.setName(ACL_KEY);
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
