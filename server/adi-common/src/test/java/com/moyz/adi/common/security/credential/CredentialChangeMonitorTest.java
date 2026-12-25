package com.moyz.adi.common.security.credential;

import com.moyz.adi.common.cosntant.RedisKeyConstant;
import com.moyz.adi.common.util.JsonUtil;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.core.task.AsyncTaskExecutor;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.ValueOperations;
import org.springframework.test.util.ReflectionTestUtils;

import java.time.Duration;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Decryption failures are counted globally in Redis; the third failure deletes the counter and
 * runs one detection under a Redis lock, caching the inventory for the endpoints.
 */
class CredentialChangeMonitorTest {

    private CredentialChangeMonitor monitor;
    private StringRedisTemplate redis;
    private ValueOperations<String, String> values;
    private CredentialStatusService statusService;

    @BeforeEach
    @SuppressWarnings("unchecked")
    void setUp() {
        monitor = new CredentialChangeMonitor();
        redis = mock(StringRedisTemplate.class);
        values = mock(ValueOperations.class);
        when(redis.opsForValue()).thenReturn(values);
        statusService = mock(CredentialStatusService.class);
        AsyncTaskExecutor executor = mock(AsyncTaskExecutor.class);
        doAnswer(inv -> {
            ((Runnable) inv.getArgument(0)).run();
            return null;
        }).when(executor).execute(any(Runnable.class));
        ReflectionTestUtils.setField(monitor, "stringRedisTemplate", redis);
        ReflectionTestUtils.setField(monitor, "credentialStatusService", statusService);
        ReflectionTestUtils.setField(monitor, "mainExecutor", executor);
    }

    @Test
    void failuresBelowThresholdOnlyIncrementTheCounterWithATtl() {
        when(values.increment(RedisKeyConstant.CREDENTIAL_DECRYPT_FAIL_COUNT)).thenReturn(1L, 2L);

        monitor.recordDecryptFailure();
        monitor.recordDecryptFailure();

        verify(redis, times(1)).expire(RedisKeyConstant.CREDENTIAL_DECRYPT_FAIL_COUNT, Duration.ofDays(1));
        verify(values, never()).setIfAbsent(eq(RedisKeyConstant.CREDENTIAL_CHANGE_CHECKING), any(), any(Duration.class));
        verify(statusService, never()).listInvalidItems();
    }

    @Test
    void thirdFailureResetsTheCounterAndCachesTheProbeResult() {
        when(values.increment(RedisKeyConstant.CREDENTIAL_DECRYPT_FAIL_COUNT)).thenReturn(3L);
        when(values.setIfAbsent(eq(RedisKeyConstant.CREDENTIAL_CHANGE_CHECKING), eq("1"), any(Duration.class)))
                .thenReturn(true);
        when(statusService.listInvalidItems())
                .thenReturn(List.of(new CredentialInvalidItem("model_platform", "openai")));

        monitor.recordDecryptFailure();

        verify(redis).delete(RedisKeyConstant.CREDENTIAL_DECRYPT_FAIL_COUNT);
        ArgumentCaptor<String> json = ArgumentCaptor.forClass(String.class);
        verify(values).set(eq(RedisKeyConstant.CREDENTIAL_CHANGE_RESULT), json.capture(), any(Duration.class));
        List<CredentialInvalidItem> cached = JsonUtil.toList(json.getValue(), CredentialInvalidItem.class);
        assertEquals(1, cached.size());
        assertEquals("openai", cached.get(0).getName());
        verify(redis).delete(RedisKeyConstant.CREDENTIAL_CHANGE_CHECKING);
    }

    @Test
    void probeIsSkippedWhenAnotherNodeHoldsTheLock() {
        when(values.increment(RedisKeyConstant.CREDENTIAL_DECRYPT_FAIL_COUNT)).thenReturn(3L);
        when(values.setIfAbsent(eq(RedisKeyConstant.CREDENTIAL_CHANGE_CHECKING), eq("1"), any(Duration.class)))
                .thenReturn(false);

        monitor.recordDecryptFailure();

        verify(statusService, never()).listInvalidItems();
        verify(values, never()).set(eq(RedisKeyConstant.CREDENTIAL_CHANGE_RESULT), any(), any(Duration.class));
        verify(redis, never()).delete(RedisKeyConstant.CREDENTIAL_CHANGE_CHECKING);
    }

    @Test
    void failuresSeenWhileTheProbeIsRunningAreIgnored() {
        when(values.increment(RedisKeyConstant.CREDENTIAL_DECRYPT_FAIL_COUNT)).thenReturn(99L);
        when(values.setIfAbsent(eq(RedisKeyConstant.CREDENTIAL_CHANGE_CHECKING), eq("1"), any(Duration.class)))
                .thenReturn(true);
        when(statusService.listInvalidItems()).thenAnswer(inv -> {
            monitor.recordDecryptFailure();
            return List.of();
        });

        monitor.recordDecryptFailure();

        verify(values, times(1)).increment(RedisKeyConstant.CREDENTIAL_DECRYPT_FAIL_COUNT);
    }

    @Test
    void cachedInventoryIsReadFromRedisWithoutProbing() {
        when(values.get(RedisKeyConstant.CREDENTIAL_CHANGE_RESULT)).thenReturn(
                JsonUtil.toJson(List.of(new CredentialInvalidItem("sys_config", "google_setting"))));

        List<CredentialInvalidItem> items = monitor.getDetectedItems();

        assertEquals(1, items.size());
        assertEquals("google_setting", items.get(0).getName());
        verify(statusService, never()).listInvalidItems();
    }

    @Test
    void missingCacheReadsAsEmptyWithoutProbing() {
        when(values.get(RedisKeyConstant.CREDENTIAL_CHANGE_RESULT)).thenReturn(null);

        assertTrue(monitor.getDetectedItems().isEmpty());

        verify(statusService, never()).listInvalidItems();
    }

    @Test
    void refreshAfterReEncryptionClearsTheCounterAndReprobes() {
        when(values.setIfAbsent(eq(RedisKeyConstant.CREDENTIAL_CHANGE_CHECKING), eq("1"), any(Duration.class)))
                .thenReturn(true);
        when(statusService.listInvalidItems()).thenReturn(List.of());

        monitor.refreshAfterReEncryption();

        verify(redis).delete(RedisKeyConstant.CREDENTIAL_DECRYPT_FAIL_COUNT);
        verify(statusService).listInvalidItems();
        verify(values).set(eq(RedisKeyConstant.CREDENTIAL_CHANGE_RESULT), any(), any(Duration.class));
    }
}
