package com.moyz.adi.common.security.credential;

import com.moyz.adi.common.cosntant.RedisKeyConstant;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import org.springframework.core.task.AsyncTaskExecutor;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.stereotype.Service;

import java.time.Duration;
import java.util.List;

/**
 * Detects whether the AES key has changed: decryption failures are counted globally
 * in Redis with a one-day TTL, and reaching {@link #FAILURE_THRESHOLD} failures runs one
 * detection that lists the stored credentials the active key cannot decrypt.
 * Ordinary reads, saves and startup never probe.
 * A Redis lock keeps a single node detecting at a time.
 */
@Slf4j
@Service
public class CredentialChangeMonitor {

    public static final int FAILURE_THRESHOLD = 3;
    public static final Duration FAILURE_COUNT_TTL = Duration.ofDays(1);
    public static final Duration PROBE_LOCK_TTL = Duration.ofMinutes(5);
    public static final Duration RESULT_TTL = Duration.ofDays(1);

    private static final ThreadLocal<Boolean> PROBE_RUNNING = ThreadLocal.withInitial(() -> false);

    @Resource
    private StringRedisTemplate stringRedisTemplate;
    @Resource
    private CredentialStatusService credentialStatusService;
    @Resource
    private AsyncTaskExecutor mainExecutor;

    /**
     * Counts one global decryption failure and starts a probe once the threshold is reached.
     * Failures observed while a probe itself is decrypting are ignored.
     */
    public void recordDecryptFailure() {
        if (Boolean.TRUE.equals(PROBE_RUNNING.get())) {
            return;
        }
        try {
            String failCountKey = RedisKeyConstant.CREDENTIAL_DECRYPT_FAIL_COUNT;
            Long count = stringRedisTemplate.opsForValue().increment(failCountKey);
            if (null == count) {
                return;
            }
            if (count == 1L) {
                stringRedisTemplate.expire(failCountKey, FAILURE_COUNT_TTL);
            }
            if (count >= FAILURE_THRESHOLD) {
                stringRedisTemplate.delete(failCountKey);
                triggerProbeAsync();
            }
        } catch (Exception e) {
            log.warn("Failed to record credential decryption failure", e);
        }
    }

    /**
     * Returns the cached detection result; empty when no detection has run.
     */
    public List<CredentialInvalidItem> getDetectedItems() {
        try {
            String resultKey = RedisKeyConstant.CREDENTIAL_CHANGE_RESULT;
            String json = stringRedisTemplate.opsForValue().get(resultKey);
            if (StringUtils.isBlank(json)) {
                return List.of();
            }
            List<CredentialInvalidItem> items =
                    JsonUtil.toList(json, CredentialInvalidItem.class);
            return null == items ? List.of() : items;
        } catch (Exception e) {
            log.warn("Failed to read the cached invalid-credential inventory", e);
            return List.of();
        }
    }

    /**
     * Clears the failure counter and re-probes after a re-encryption, so the status endpoints
     * reflect the data left by the sweep.
     */
    public void refreshAfterReEncryption() {
        try {
            stringRedisTemplate.delete(RedisKeyConstant.CREDENTIAL_DECRYPT_FAIL_COUNT);
            probeOnce();
        } catch (Exception e) {
            log.warn("Failed to refresh the invalid-credential inventory", e);
        }
    }

    /**
     * Reports a decryption failure from code without access to the Spring context.
     * Never throws: failure tracking must not mask the original decryption error.
     */
    public static void notifyDecryptFailure() {
        try {
            CredentialChangeMonitor monitor = SpringUtil.getBean(CredentialChangeMonitor.class);
            if (null != monitor) {
                monitor.recordDecryptFailure();
            }
        } catch (Exception e) {
            log.debug("Credential degradation monitor is unavailable", e);
        }
    }

    private void triggerProbeAsync() {
        try {
            mainExecutor.execute(this::probeOnce);
        } catch (Exception e) {
            log.warn("Failed to schedule the credential-change detection", e);
        }
    }

    private void probeOnce() {
        try {
            String checkKey = RedisKeyConstant.CREDENTIAL_CHANGE_CHECKING;
            Boolean locked = stringRedisTemplate.opsForValue()
                    .setIfAbsent(checkKey, "1", PROBE_LOCK_TTL);
            if (!Boolean.TRUE.equals(locked)) {
                return;
            }
            try {
                List<CredentialInvalidItem> items = probeSafely();
                stringRedisTemplate.opsForValue().set(RedisKeyConstant.CREDENTIAL_CHANGE_RESULT,
                        JsonUtil.toJson(items), RESULT_TTL);
            } finally {
                stringRedisTemplate.delete(checkKey);
            }
        } catch (Exception e) {
            log.error("Failed to detect credentials that fail to decrypt", e);
        }
    }

    private List<CredentialInvalidItem> probeSafely() {
        PROBE_RUNNING.set(true);
        try {
            return credentialStatusService.listInvalidItems();
        } finally {
            PROBE_RUNNING.remove();
        }
    }
}
