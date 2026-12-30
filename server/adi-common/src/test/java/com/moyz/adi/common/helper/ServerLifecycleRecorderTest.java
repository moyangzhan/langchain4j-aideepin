package com.moyz.adi.common.helper;

import com.moyz.adi.common.service.SysLogService;
import com.moyz.adi.common.util.LocalCache;
import org.junit.jupiter.api.AfterEach;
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

class ServerLifecycleRecorderTest {

    private ServerLifecycleRecorder recorder;
    private SysLogService sysLogService;

    @BeforeEach
    void setUp() {
        recorder = new ServerLifecycleRecorder();
        sysLogService = mock(SysLogService.class);
        ReflectionTestUtils.setField(recorder, "sysLogService", sysLogService);
        ReflectionTestUtils.setField(recorder, "port", 9999);
        LocalCache.INSTANCE_UUID = "test-instance-uuid";
    }

    @AfterEach
    void tearDown() {
        LocalCache.INSTANCE_UUID = null;
    }

    @Test
    void startupRecordWritesTheIpPortAndInstanceUuidRemarkAndPassesTheStartupDuration() {
        recorder.recordStartup(12500L);

        ArgumentCaptor<String> remarkCaptor = ArgumentCaptor.forClass(String.class);
        verify(sysLogService).recordStartup(remarkCaptor.capture(), eq(12500));
        String remark = remarkCaptor.getValue();
        assertTrue(remark.startsWith("ip="), remark);
        assertTrue(remark.contains(";port=9999;"), remark);
        assertTrue(remark.contains(";instance=test-instance-uuid"), remark);
        assertFalse(remark.contains("startup"), remark);
    }

    @Test
    void shutdownRecordWritesTheSameRemarkShapeThroughTheShutdownScene() {
        recorder.recordShutdown();

        ArgumentCaptor<String> remarkCaptor = ArgumentCaptor.forClass(String.class);
        verify(sysLogService).recordShutdown(remarkCaptor.capture());
        String remark = remarkCaptor.getValue();
        assertTrue(remark.startsWith("ip="), remark);
        assertTrue(remark.contains(";port=9999;"), remark);
        assertTrue(remark.contains(";instance=test-instance-uuid"), remark);
    }

    @Test
    void resolveInstanceIpAlwaysReturnsAnAddress() {
        assertNotNull(recorder.resolveInstanceIp());
    }
}
