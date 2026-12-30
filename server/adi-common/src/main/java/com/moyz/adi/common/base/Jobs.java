package com.moyz.adi.common.base;

import com.moyz.adi.common.annotation.DistributeLock;
import com.moyz.adi.common.cosntant.RedisKeyConstant;
import com.moyz.adi.common.service.FileGcService;
import com.moyz.adi.common.service.KnowledgeBaseService;
import com.moyz.adi.common.service.ModelHealthService;
import com.moyz.adi.common.service.SysConfigService;
import com.moyz.adi.common.service.WorkflowRuntimeService;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.springframework.scheduling.annotation.Scheduled;
import org.springframework.stereotype.Component;

@Slf4j
@Component
public class Jobs {

    @Resource
    private KnowledgeBaseService knowledgeBaseService;

    @Resource
    private SysConfigService sysConfigService;

    @Resource
    private ModelHealthService modelHealthService;

    @Resource
    private WorkflowRuntimeService workflowRuntimeService;

    @Resource
    private FileGcService fileGcService;

    /**
     * Expiry threshold for runtimes stuck waiting for user input, in minutes.
     */
    private static final int WAITING_INPUT_TIMEOUT_MINUTES = 30;

    /**
     * Every instance fires @Scheduled under multi-instance deployment.
     * The lock only guarantees mutual exclusion at any instant.
     * An instance firing at a staggered time still runs the job, so tasks must be idempotent.
     */
    @DistributeLock(redisKey = RedisKeyConstant.LOCK_JOBS_HEALTH_CHECK, expireInSeconds = 600, continueIfAcquireFail = false)
    @Scheduled(initialDelay = 180_000, fixedDelay = 10 * 60_000)
    public void scheduledHealthCheck() {
        log.info("Scheduled health check starting");
        modelHealthService.checkAll();
    }

    /**
     * Refresh this instance's LocalCache periodically.
     */
    @Scheduled(initialDelay = 10 * 60 * 1000, fixedDelay = 10 * 60_000)
    public void reloadConfig() {
        sysConfigService.loadAndCache();
    }

    @DistributeLock(redisKey = RedisKeyConstant.LOCK_JOBS_KB_STATISTIC, expireInSeconds = 300, continueIfAcquireFail = false)
    @Scheduled(fixedDelay = 60_000)
    public void run() {
        knowledgeBaseService.updateStatistic();
    }

    /**
     * Expire runtimes stuck in WAITING_INPUT past the threshold:
     * fail them and clear the checkpoint blob; an expired run is not resumable.
     */
    @DistributeLock(redisKey = RedisKeyConstant.LOCK_JOBS_WF_EXPIRE, expireInSeconds = 120, continueIfAcquireFail = false)
    @Scheduled(fixedDelay = 60_000)
    public void expireWaitingInput() {
        int expired = workflowRuntimeService.expireWaitingInput(WAITING_INPUT_TIMEOUT_MINUTES);
        if (expired > 0) {
            log.warn("Expired {} waiting-input workflow runtime(s) older than {} minutes", expired, WAITING_INPUT_TIMEOUT_MINUTES);
        }
    }

    /**
     * Reclaim unreferenced files; off by default, controlled by the file_gc_enabled switch.
     */
    @DistributeLock(redisKey = RedisKeyConstant.LOCK_JOBS_FILE_GC, expireInSeconds = 6 * 3600,
            continueIfAcquireFail = false, unlockByTimeout = true)
    @Scheduled(initialDelay = 300_000, fixedDelay = 24 * 3600_000)
    public void gcUnreferencedFiles() {
        fileGcService.gc();
    }
}
