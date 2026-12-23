package com.moyz.adi.common.helper;

import com.moyz.adi.common.service.SysLogService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;

import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;

class StartupLogRecorderTest {

    private StartupLogRecorder recorder;
    private SysLogService sysLogService;

    @BeforeEach
    void setUp() {
        recorder = new StartupLogRecorder();
        sysLogService = mock(SysLogService.class);
        ReflectionTestUtils.setField(recorder, "sysLogService", sysLogService);
    }

    @Test
    void recordWritesTheIpRemarkAndPassesTheStartupDuration() {
        recorder.record(12500L);

        ArgumentCaptor<String> remarkCaptor = ArgumentCaptor.forClass(String.class);
        verify(sysLogService).recordStartup(remarkCaptor.capture(), eq(12500));
        String remark = remarkCaptor.getValue();
        assertTrue(remark.startsWith("ip="), remark);
        assertFalse(remark.contains("startup"), remark);
    }

    @Test
    void resolveInstanceIpAlwaysReturnsAnAddress() {
        assertNotNull(recorder.resolveInstanceIp());
    }
}
