package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.baomidou.mybatisplus.spring.service.impl.ServiceImpl;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.dto.SysLogDto;
import com.moyz.adi.common.dto.SysLogSearchReq;
import com.moyz.adi.common.entity.SysLog;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.enums.SysLogScene;
import com.moyz.adi.common.mapper.SysLogMapper;
import com.moyz.adi.common.util.LocalDateTimeUtil;
import com.moyz.adi.common.util.MPPageUtil;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import org.springframework.context.annotation.Lazy;
import org.springframework.stereotype.Service;

import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;

/**
 * Append-only log of system-level events: credential re-encryption, sys_config edits
 * and one startup or shutdown row per instance (the instance ip, port and uuid go to remark).
 * before_value/after_value hold the values as they are stored in the database,
 * so encrypted rows are logged as ciphertext and plaintext rows stay readable;
 * rows without a single before/after (startup, bulk re-encryption) store empty strings.
 * A failed log write is logged and swallowed: logging never blocks the operation it describes.
 * remark is capped at MAX_REMARK_LENGTH characters.
 */
@Slf4j
@Service
public class SysLogService extends ServiceImpl<SysLogMapper, SysLog> {

    /**
     * Operator placeholder values: the column is not null.
     * Real operators are positive ids, -1 marks a system-initiated entry,
     * and 0 means the caller did not specify one (the column default).
     * Per the schema-wide convention, numeric fields default to 0,
     * unless they carry a special meaning.
     */
    public static final long SYSTEM_USER_ID = -1L;
    public static final long UNSPECIFIED_USER_ID = 0L;

    private static final int MAX_REMARK_LENGTH = 2000;

    @Lazy
    @Resource
    private UserService userService;

    public void record(SysLogScene scene, Long userId, String beforeValue, String afterValue, String remark, int duration) {
        try {
            SysLog row = new SysLog();
            row.setUserId(null == userId ? UNSPECIFIED_USER_ID : userId);
            row.setScene(scene.getKey());
            row.setBeforeValue(null == beforeValue ? "" : beforeValue);
            row.setAfterValue(null == afterValue ? "" : afterValue);
            row.setRemark(truncateRemark(null == remark ? "" : remark));
            row.setDuration(duration);
            baseMapper.insert(row);
        } catch (Exception e) {
            log.error("Failed to write a system log row, scene:{}", scene.getKey(), e);
        }
    }

    /**
     * Same as record, with the operator taken from the current request context.
     * Callers of this variant are system or admin surfaces,
     * so a missing context still counts as system-initiated (-1) rather than unspecified (0).
     */
    public void recordForCurrentUser(SysLogScene scene, String beforeValue, String afterValue, String remark, int duration) {
        User user = ThreadContext.getCurrentUser();
        record(scene, null == user ? SYSTEM_USER_ID : user.getId(), beforeValue, afterValue, remark, duration);
    }

    /**
     * Records one instance startup; the caller supplies the remark identifying the instance
     * and the startup duration in milliseconds.
     */
    public void recordStartup(String remark, int duration) {
        record(SysLogScene.SERVER_STARTUP, SYSTEM_USER_ID, null, null, remark, duration);
    }

    /**
     * Records one instance shutdown; the caller supplies the remark identifying the instance.
     * The duration column stays 0.
     */
    public void recordShutdown(String remark) {
        record(SysLogScene.SERVER_SHUTDOWN, SYSTEM_USER_ID, null, null, remark, 0);
    }

    public List<String> sceneKeys() {
        return Arrays.stream(SysLogScene.values()).map(SysLogScene::getKey).toList();
    }

    public Page<SysLogDto> search(SysLogSearchReq req, Integer currentPage, Integer pageSize) {
        LambdaQueryWrapper<SysLog> wrapper = new LambdaQueryWrapper<>();
        if (StringUtils.isNotBlank(req.getScene())) {
            wrapper.like(SysLog::getScene, req.getScene());
        }
        if (null != req.getCreateTime() && req.getCreateTime().length == 2) {
            wrapper.between(SysLog::getCreateTime,
                    LocalDateTimeUtil.parse(req.getCreateTime()[0]),
                    LocalDateTimeUtil.parse(req.getCreateTime()[1]));
        }
        if (StringUtils.isNotBlank(req.getUserName())) {
            List<Long> userIds = userService.lambdaQuery()
                    .like(User::getName, req.getUserName())
                    .list()
                    .stream()
                    .map(User::getId)
                    .collect(Collectors.toList());
            if (userIds.isEmpty()) {
                return new Page<>();
            }
            wrapper.in(SysLog::getUserId, userIds);
        }
        wrapper.eq(SysLog::getIsDeleted, false);
        wrapper.orderByDesc(SysLog::getCreateTime);
        wrapper.orderByDesc(SysLog::getId);
        Page<SysLog> page = baseMapper.selectPage(new Page<>(currentPage, pageSize), wrapper);

        List<Long> userIds = page.getRecords().stream()
                .map(SysLog::getUserId)
                .filter(id -> null != id && id > 0)
                .distinct()
                .collect(Collectors.toList());
        Map<Long, String> idToName = userIds.isEmpty() ? Map.of() : userService.lambdaQuery()
                .in(User::getId, userIds)
                .list()
                .stream()
                .collect(Collectors.toMap(User::getId, User::getName, (a, b) -> a));
        return MPPageUtil.convertToPage(page, new Page<>(), SysLogDto.class, (src, dto) -> {
            dto.setUserName(idToName.get(src.getUserId()));
            return dto;
        });
    }

    private String truncateRemark(String remark) {
        if (null == remark || remark.length() <= MAX_REMARK_LENGTH) {
            return remark;
        }
        log.warn("Truncating a system log remark from {} to {} characters", remark.length(), MAX_REMARK_LENGTH);
        return remark.substring(0, MAX_REMARK_LENGTH);
    }
}
