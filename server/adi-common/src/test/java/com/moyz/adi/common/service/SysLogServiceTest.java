package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.moyz.adi.common.dto.SysLogDto;
import com.moyz.adi.common.dto.SysLogSearchReq;
import com.moyz.adi.common.entity.SysLog;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.enums.SysLogScene;
import com.moyz.adi.common.mapper.SysLogMapper;
import com.moyz.adi.common.mapper.UserMapper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;

import java.time.LocalDateTime;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Rows are appended with the operator resolved from the request context.
 * The column is not null: a real operator is a positive id, a system-initiated entry stores -1,
 * and an unspecified operator stores 0 (the column default per the schema-wide numeric convention).
 * Startup and shutdown rows are recorded with the system operator and the instance identity in remark.
 */
class SysLogServiceTest {

    private SysLogService service;
    private SysLogMapper mapper;
    private UserMapper userMapper;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), SysLog.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), User.class);
        service = new SysLogService();
        mapper = mock(SysLogMapper.class);
        ReflectionTestUtils.setField(service, "baseMapper", mapper);
        UserService userService = new UserService();
        userMapper = mock(UserMapper.class);
        ReflectionTestUtils.setField(userService, "baseMapper", userMapper);
        ReflectionTestUtils.setField(userService, "entityClass", User.class);
        ReflectionTestUtils.setField(service, "userService", userService);
    }

    @Test
    void recordNormalizesAMissingOperatorToUnspecified() {
        service.record(SysLogScene.CREDENTIAL_REENCRYPT, null, null, null, "reencrypted=3", 3000);

        ArgumentCaptor<SysLog> captor = ArgumentCaptor.forClass(SysLog.class);
        verify(mapper).insert(captor.capture());
        assertEquals(0L, captor.getValue().getUserId());
        assertEquals("credential_reencrypt", captor.getValue().getScene());
        assertEquals("", captor.getValue().getBeforeValue());
        assertEquals("", captor.getValue().getAfterValue());
        assertEquals("reencrypted=3", captor.getValue().getRemark());
        assertEquals(3000, captor.getValue().getDuration());
    }

    @Test
    void recordKeepsARealOperatorId() {
        service.record(SysLogScene.OSS_ALI, 42L, "old", "new", null, 0);

        ArgumentCaptor<SysLog> captor = ArgumentCaptor.forClass(SysLog.class);
        verify(mapper).insert(captor.capture());
        assertEquals(42L, captor.getValue().getUserId());
        assertEquals("", captor.getValue().getRemark());
    }

    @Test
    void recordForCurrentUserFallsBackToTheSystemPlaceholderWithoutAContext() {
        service.recordForCurrentUser(SysLogScene.CREDENTIAL_REENCRYPT, null, null, null, 0);

        ArgumentCaptor<SysLog> captor = ArgumentCaptor.forClass(SysLog.class);
        verify(mapper).insert(captor.capture());
        assertEquals(-1L, captor.getValue().getUserId());
    }

    @Test
    void recordStartupStoresTheInstanceRemarkUnderTheStartupScene() {
        service.recordStartup("ip=10.0.0.1;port=9999;instance=uuid-1", 12000);

        ArgumentCaptor<SysLog> captor = ArgumentCaptor.forClass(SysLog.class);
        verify(mapper).insert(captor.capture());
        assertEquals(-1L, captor.getValue().getUserId());
        assertEquals("server_startup", captor.getValue().getScene());
        assertEquals("", captor.getValue().getBeforeValue());
        assertEquals("", captor.getValue().getAfterValue());
        assertEquals("ip=10.0.0.1;port=9999;instance=uuid-1", captor.getValue().getRemark());
        assertEquals(12000, captor.getValue().getDuration());
    }

    @Test
    void recordShutdownStoresTheInstanceRemarkUnderTheShutdownScene() {
        service.recordShutdown("ip=10.0.0.1;port=9999;instance=uuid-1");

        ArgumentCaptor<SysLog> captor = ArgumentCaptor.forClass(SysLog.class);
        verify(mapper).insert(captor.capture());
        assertEquals(-1L, captor.getValue().getUserId());
        assertEquals("server_shutdown", captor.getValue().getScene());
        assertEquals("", captor.getValue().getBeforeValue());
        assertEquals("", captor.getValue().getAfterValue());
        assertEquals("ip=10.0.0.1;port=9999;instance=uuid-1", captor.getValue().getRemark());
        assertEquals(0, captor.getValue().getDuration());
    }

    @Test
    void recordTruncatesAnOverLongRemarkToTheCap() {
        service.record(SysLogScene.CREDENTIAL_REENCRYPT, null, null, null, "x".repeat(2500), 0);

        ArgumentCaptor<SysLog> captor = ArgumentCaptor.forClass(SysLog.class);
        verify(mapper).insert(captor.capture());
        assertEquals(2000, captor.getValue().getRemark().length());
    }

    @Test
    void recordSwallowsALogWriteFailureSoItNeverBlocksTheAuditedOperation() {
        when(mapper.insert(any(SysLog.class))).thenThrow(new RuntimeException("db down"));

        assertDoesNotThrow(() -> service.record(SysLogScene.CREDENTIAL_REENCRYPT, null, null, null, "reencrypted=3", 3000));
        verify(mapper).insert(any(SysLog.class));
    }

    @Test
    @SuppressWarnings("unchecked")
    void searchFiltersBySceneAndTimeAndFillsTheOperatorName() {
        SysLog row = log(10L, 5L, "sys_config:default_locale", "old", "new", "config");
        Page<SysLog> dbPage = new Page<>(1, 10);
        dbPage.setRecords(List.of(row));
        dbPage.setTotal(1);
        when(mapper.selectPage(any(), any())).thenReturn(dbPage);
        when(userMapper.selectList(any())).thenReturn(List.of(user(5L, "alice")));

        SysLogSearchReq req = new SysLogSearchReq();
        req.setScene("sys_config");
        req.setUserName("ali");
        req.setCreateTime(new Long[]{1764560000000L, 1764650000000L});

        Page<SysLogDto> page = service.search(req, 1, 10);

        assertEquals(1, page.getRecords().size());
        assertEquals("alice", page.getRecords().get(0).getUserName());
        assertEquals("sys_config:default_locale", page.getRecords().get(0).getScene());

        ArgumentCaptor<Wrapper<SysLog>> wrapperCaptor = ArgumentCaptor.forClass(Wrapper.class);
        verify(mapper).selectPage(any(), wrapperCaptor.capture());
        String sql = wrapperCaptor.getValue().getSqlSegment();
        assertTrue(sql.contains("scene"), sql);
        assertTrue(sql.contains("create_time"), sql);
        assertTrue(sql.contains("user_id"), sql);
    }

    @Test
    void searchReturnsAnEmptyPageWhenNoUserMatchesTheNameFilter() {
        when(userMapper.selectList(any())).thenReturn(List.of());
        SysLogSearchReq req = new SysLogSearchReq();
        req.setUserName("nobody");

        Page<SysLogDto> page = service.search(req, 1, 10);

        assertTrue(page.getRecords().isEmpty());
        verify(mapper, never()).selectPage(any(), any());
    }

    private static SysLog log(long id, long userId, String scene, String before, String after, String remark) {
        SysLog row = new SysLog();
        row.setId(id);
        row.setUserId(userId);
        row.setScene(scene);
        row.setBeforeValue(before);
        row.setAfterValue(after);
        row.setRemark(remark);
        row.setCreateTime(LocalDateTime.of(2026, 12, 1, 10, 0));
        return row;
    }

    private static User user(long id, String name) {
        User user = new User();
        user.setId(id);
        user.setName(name);
        return user;
    }
}
