package com.moyz.adi.common.file;

import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.LocalCache;
import com.moyz.adi.common.util.SpringUtil;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * With the Aliyun OSS config row missing or blank (e.g. degraded after an AES key change),
 * initialization skips instead of throwing,
 * and later storage operations fail with a distinguishable storage-unavailable error.
 */
class AliyunOssFileHelperDegradedTest {

    private AliyunOssFileHelper helper;

    @BeforeEach
    void setUp() {
        LocalCache.CONFIGS.clear();
        LocalCache.CONFIGS.put(AdiConstant.SysConfigKey.STORAGE_LOCATION, "1");
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(anyString(), any(), any(), any())).thenAnswer(inv -> inv.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
        helper = new AliyunOssFileHelper();
    }

    @AfterEach
    void tearDown() {
        LocalCache.CONFIGS.clear();
    }

    @Test
    void initSurvivesAMissingOssRow() {
        assertDoesNotThrow(helper::init);
        assertThrows(BaseException.class, () -> helper.saveObj("data".getBytes(), "name"));
    }

    @Test
    void initSurvivesABlankOssRow() {
        LocalCache.CONFIGS.put(AdiConstant.SysConfigKey.STORAGE_LOCATION_ALI_OSS, "");

        assertDoesNotThrow(helper::init);
        assertThrows(BaseException.class, () -> helper.doesObjectExist("name"));
    }
}
