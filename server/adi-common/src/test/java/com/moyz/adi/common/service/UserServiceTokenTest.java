package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.dto.LoginReq;
import com.moyz.adi.common.dto.LoginResp;
import com.moyz.adi.common.dto.UserEditReq;
import com.moyz.adi.common.dto.UserUpdateReq;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.enums.UserStatusEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.UserMapper;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.InOrder;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.data.redis.core.SetOperations;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.ValueOperations;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.startsWith;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mindrot.jbcrypt.BCrypt.gensalt;
import static org.mindrot.jbcrypt.BCrypt.hashpw;

/**
 * 令牌生命周期：登录签发并登记；冻结、登录竞态、改密码、登出按范围吊销；激活不再产生令牌。
 * <p>
 * Token lifecycle: login issues and registers; freeze, login race, password change and logout revoke in scope; activation issues nothing.
 */
class UserServiceTokenTest {

    private static final String PASSWORD = "correct-pass";
    private static final String HASHED_PASSWORD = hashpw(PASSWORD, gensalt());
    private static final String TARGET_UUID = "target-uuid";
    private static final String USER_TOKENS_KEY = "user:tokens:1";
    private static final long TOKEN_EXPIRE_HOURS = 8L;

    private UserService userService;
    private UserMapper userMapper;
    private StringRedisTemplate redis;
    private ValueOperations<String, String> values;
    private SetOperations<String, String> sets;

    @BeforeEach
    @SuppressWarnings("unchecked")
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), User.class);

        userService = new UserService();
        userMapper = mock(UserMapper.class);
        ReflectionTestUtils.setField(userService, "baseMapper", userMapper);
        ReflectionTestUtils.setField(userService, "entityClass", User.class);
        redis = mock(StringRedisTemplate.class);
        values = mock(ValueOperations.class);
        sets = mock(SetOperations.class);
        when(redis.opsForValue()).thenReturn(values);
        when(redis.opsForSet()).thenReturn(sets);
        ReflectionTestUtils.setField(userService, "stringRedisTemplate", redis);

        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any()))
                .thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
    }

    @AfterEach
    void tearDown() {
        ThreadContext.unload();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void frozenAccountLoginIsRejectedBeforeAnyTokenIsIssued() {
        stubFound(user(1L, UserStatusEnum.FREEZE));

        BaseException exception = assertThrows(BaseException.class, () -> userService.login(loginReq()));
        assertEquals("A0070", exception.getCode());
        verify(values, never()).set(anyString(), anyString(), anyLong(), any(TimeUnit.class));
        verify(sets, never()).add(anyString(), any(String[].class));
    }

    @Test
    void loginIssuesTokenAndRegistersItInTheRegistry() {
        stubFound(user(1L, UserStatusEnum.NORMAL));

        String token = userService.login(loginReq()).getToken();

        assertNotNull(token);
        verify(values).set(eq("user:token:" + token), anyString(), eq(TOKEN_EXPIRE_HOURS), eq(TimeUnit.HOURS));
        verify(sets).add(USER_TOKENS_KEY, token);
        verify(redis).expire(USER_TOKENS_KEY, TOKEN_EXPIRE_HOURS, TimeUnit.HOURS);
    }

    @Test
    void loginRacingFreezeRevokesTheJustIssuedToken() {
        stubFound(user(1L, UserStatusEnum.NORMAL));
        when(userMapper.selectById(1L)).thenReturn(user(1L, UserStatusEnum.FREEZE));
        AtomicReference<String> issuedToken = new AtomicReference<>();
        doAnswer(invocation -> {
            String tokenKey = invocation.getArgument(0);
            issuedToken.set(tokenKey.substring("user:token:".length()));
            return null;
        }).when(values).set(anyString(), anyString(), anyLong(), any(TimeUnit.class));
        when(sets.members(USER_TOKENS_KEY)).thenAnswer(invocation -> Set.of(issuedToken.get()));

        BaseException exception = assertThrows(BaseException.class, () -> userService.login(loginReq()));
        assertEquals("A0070", exception.getCode());

        assertNotNull(issuedToken.get());
        verify(redis).delete(argThat((List<String> keys) -> keys.contains("user:token:" + issuedToken.get())));
        verify(sets).remove(eq(USER_TOKENS_KEY), any(String[].class));
    }

    @Test
    void freezeRevokesAllTokensBeforeWritingDatabase() {
        ThreadContext.setCurrentUser(user(9L, UserStatusEnum.NORMAL));
        stubFound(user(1L, UserStatusEnum.NORMAL));
        when(sets.members(USER_TOKENS_KEY)).thenReturn(Set.of("tok-a", "tok-b"));
        when(redis.delete(anyList())).thenReturn(2L);
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        userService.freeze(TARGET_UUID);

        InOrder order = inOrder(sets, userMapper);
        order.verify(sets).members(USER_TOKENS_KEY);
        order.verify(userMapper).updateById(any(User.class));
        order.verify(sets).members(USER_TOKENS_KEY);
        verify(redis, atLeastOnce()).delete(argThat((List<String> keys) ->
                keys.contains("user:token:tok-a") && keys.contains("user:token:tok-b")));
        verify(sets, atLeastOnce()).remove(eq(USER_TOKENS_KEY), any(String[].class));
        assertEquals(UserStatusEnum.FREEZE, capturedUpdateStatus());
    }

    @Test
    void adminCannotFreezeSelf() {
        User self = user(1L, UserStatusEnum.NORMAL);
        ThreadContext.setCurrentUser(self);
        stubFound(self);

        BaseException exception = assertThrows(BaseException.class, () -> userService.freeze(TARGET_UUID));
        assertEquals("A0071", exception.getCode());
        verify(sets, never()).members(anyString());
        verify(userMapper, never()).updateById(any(User.class));
    }

    @Test
    void editUserRevokesAllTokensWhenStatusChanges() {
        ThreadContext.setCurrentUser(user(9L, UserStatusEnum.NORMAL));
        stubFound(user(1L, UserStatusEnum.NORMAL));
        when(sets.members(USER_TOKENS_KEY)).thenReturn(Set.of("tok-a"));
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        UserEditReq req = new UserEditReq();
        req.setUuid(TARGET_UUID);
        req.setUserStatus(UserStatusEnum.FREEZE);
        userService.editUser(req);

        InOrder order = inOrder(sets, userMapper);
        order.verify(sets).members(USER_TOKENS_KEY);
        order.verify(userMapper).updateById(any(User.class));
        order.verify(sets).members(USER_TOKENS_KEY);
        verify(redis, atLeastOnce()).delete(argThat((List<String> keys) -> keys.contains("user:token:tok-a")));
        verify(sets, atLeastOnce()).remove(eq(USER_TOKENS_KEY), any(String[].class));
    }

    @Test
    void editUserKeepsTokensWhenNothingSensitiveChanges() {
        ThreadContext.setCurrentUser(user(9L, UserStatusEnum.NORMAL));
        stubFound(user(1L, UserStatusEnum.NORMAL));
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        UserEditReq req = new UserEditReq();
        req.setUuid(TARGET_UUID);
        req.setName("new-name");
        userService.editUser(req);

        verify(sets, never()).members(anyString());
    }

    @Test
    void editUserAdminFlagChangeRevokesAllTokens() {
        ThreadContext.setCurrentUser(user(9L, UserStatusEnum.NORMAL));
        User target = user(1L, UserStatusEnum.NORMAL);
        target.setIsAdmin(true);
        stubFound(target);
        when(sets.members(USER_TOKENS_KEY)).thenReturn(Set.of("tok-a"));
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        UserEditReq req = new UserEditReq();
        req.setUuid(TARGET_UUID);
        req.setIsAdmin(false);
        userService.editUser(req);

        InOrder order = inOrder(sets, userMapper);
        order.verify(sets).members(USER_TOKENS_KEY);
        order.verify(userMapper).updateById(any(User.class));
        order.verify(sets).members(USER_TOKENS_KEY);
        verify(redis, atLeastOnce()).delete(argThat((List<String> keys) -> keys.contains("user:token:tok-a")));
        assertEquals(Boolean.FALSE, capturedUpdate().getIsAdmin());
    }

    @Test
    void adminCannotDemoteSelf() {
        User self = user(1L, UserStatusEnum.NORMAL);
        self.setIsAdmin(true);
        ThreadContext.setCurrentUser(self);
        stubFound(self);

        UserEditReq req = new UserEditReq();
        req.setUuid(TARGET_UUID);
        req.setIsAdmin(false);
        BaseException exception = assertThrows(BaseException.class, () -> userService.editUser(req));
        assertEquals("A0071", exception.getCode());
        verify(userMapper, never()).updateById(any(User.class));
    }

    @Test
    void modifyPasswordKeepsCurrentTokenAndRevokesOthers() {
        User self = user(1L, UserStatusEnum.NORMAL);
        self.setPassword(HASHED_PASSWORD);
        ThreadContext.setCurrentUser(self);
        ThreadContext.setToken("cur-token");
        when(sets.members(USER_TOKENS_KEY)).thenReturn(Set.of("cur-token", "old-1", "old-2"));
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        userService.modifyPassword(PASSWORD, "new-password");

        verify(redis).delete(argThat((List<String> keys) ->
                keys.contains("user:token:old-1") && keys.contains("user:token:old-2")
                        && !keys.contains("user:token:cur-token")));
        verify(sets).remove(eq(USER_TOKENS_KEY), any(Object[].class));
    }

    @Test
    void logoutRemovesTheTokenFromTheRegistry() {
        ThreadContext.setCurrentUser(user(1L, UserStatusEnum.NORMAL));
        ThreadContext.setToken("tok-1");

        userService.logout();

        verify(redis).delete("user:token:tok-1");
        verify(sets).remove(USER_TOKENS_KEY, "tok-1");
    }

    @Test
    void activationNoLongerIssuesAnyToken() {
        when(values.get("auth:activeCode:code-1")).thenReturn("u1@example.com");
        stubFound(user(1L, UserStatusEnum.WAIT_CONFIRM));
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        userService.active("code-1");

        verify(values, never()).set(anyString(), anyString(), anyLong(), any(TimeUnit.class));
        verify(sets, never()).add(anyString(), any(String[].class));
    }

    @Test
    void frozenAccountWithWrongPasswordStillGetsGenericLoginError() {
        stubFound(user(1L, UserStatusEnum.FREEZE));
        LoginReq wrongPassword = loginReq();
        wrongPassword.setPassword("wrong-pass");

        BaseException exception = assertThrows(BaseException.class, () -> userService.login(wrongPassword));
        assertEquals("A0004", exception.getCode());
        verify(values, never()).set(startsWith("user:token:"), anyString(), anyLong(), any(TimeUnit.class));
        verify(sets, never()).add(anyString(), any(String[].class));
    }

    @Test
    void editUserPasswordChangeRevokesAllTokens() {
        ThreadContext.setCurrentUser(user(9L, UserStatusEnum.NORMAL));
        stubFound(user(1L, UserStatusEnum.NORMAL));
        when(sets.members(USER_TOKENS_KEY)).thenReturn(Set.of("tok-a"));
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        UserEditReq req = new UserEditReq();
        req.setUuid(TARGET_UUID);
        req.setPassword("new-password");
        userService.editUser(req);

        InOrder order = inOrder(sets, userMapper);
        order.verify(sets).members(USER_TOKENS_KEY);
        order.verify(userMapper).updateById(any(User.class));
        order.verify(sets).members(USER_TOKENS_KEY);
        verify(redis, atLeastOnce()).delete(argThat((List<String> keys) -> keys.contains("user:token:tok-a")));
        assertTrue(capturedUpdate().getPassword().startsWith("$2a$"));
    }

    @Test
    void loginRecheckWithMissingAccountRevokesTheIssuedToken() {
        stubFound(user(1L, UserStatusEnum.NORMAL));
        when(userMapper.selectById(1L)).thenReturn(null);
        AtomicReference<String> issuedToken = new AtomicReference<>();
        doAnswer(invocation -> {
            String tokenKey = invocation.getArgument(0);
            issuedToken.set(tokenKey.substring("user:token:".length()));
            return null;
        }).when(values).set(anyString(), anyString(), anyLong(), any(TimeUnit.class));
        when(sets.members(USER_TOKENS_KEY)).thenAnswer(invocation -> Set.of(issuedToken.get()));

        BaseException exception = assertThrows(BaseException.class, () -> userService.login(loginReq()));
        assertEquals("A0070", exception.getCode());
        assertNotNull(issuedToken.get());
        verify(redis).delete(argThat((List<String> keys) -> keys.contains("user:token:" + issuedToken.get())));
    }

    @Test
    void frozenAccountLoginSweepsLeftoverTokens() {
        stubFound(user(1L, UserStatusEnum.FREEZE));
        when(sets.members(USER_TOKENS_KEY)).thenReturn(Set.of("legacy-tok"));

        BaseException exception = assertThrows(BaseException.class, () -> userService.login(loginReq()));
        assertEquals("A0070", exception.getCode());
        verify(redis).delete(argThat((List<String> keys) -> keys.contains("user:token:legacy-tok")));
        verify(sets, atLeastOnce()).remove(eq(USER_TOKENS_KEY), any(String[].class));
        verify(values, never()).set(startsWith("user:token:"), anyString(), anyLong(), any(TimeUnit.class));
    }

    @Test
    void isActiveCoversExistenceDeletionAndStatus() {
        assertTrue(userService.isActive(user(1L, UserStatusEnum.NORMAL)));
        assertFalse(userService.isActive(null));
        assertFalse(userService.isActive(user(1L, UserStatusEnum.WAIT_CONFIRM)));
        assertFalse(userService.isActive(user(1L, UserStatusEnum.FREEZE)));
        User deleted = user(1L, UserStatusEnum.NORMAL);
        deleted.setIsDeleted(true);
        assertFalse(userService.isActive(deleted));
    }

    @Test
    void modifyPasswordWithEmptyRegistryChangesNothingBeyondTheDatabase() {
        User self = user(1L, UserStatusEnum.NORMAL);
        self.setPassword(HASHED_PASSWORD);
        ThreadContext.setCurrentUser(self);
        ThreadContext.setToken("cur-token");
        when(sets.members(USER_TOKENS_KEY)).thenReturn(Set.of());
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        userService.modifyPassword(PASSWORD, "new-password");

        verify(redis, never()).delete(anyList());
        verify(sets, never()).remove(anyString(), any(String[].class));
    }

    @Test
    void updateConfigRefreshesSnapshotAndReRegistersTheToken() {
        User self = user(1L, UserStatusEnum.NORMAL);
        ThreadContext.setCurrentUser(self);
        ThreadContext.setToken("cur-token");
        when(userMapper.updateById(any(User.class))).thenReturn(1);
        when(userMapper.selectById(1L)).thenReturn(self);

        userService.updateConfig(new UserUpdateReq());

        verify(values).set(eq("user:token:cur-token"), anyString(), eq(TOKEN_EXPIRE_HOURS), eq(TimeUnit.HOURS));
        verify(sets).add(USER_TOKENS_KEY, "cur-token");
        verify(redis).expire(USER_TOKENS_KEY, TOKEN_EXPIRE_HOURS, TimeUnit.HOURS);
        verify(redis, never()).delete(anyString());
        verify(sets, never()).remove(anyString(), any(String[].class));
    }

    @Test
    void updateConfigRacingFreezeRevokesTheRefreshedSnapshot() {
        User self = user(1L, UserStatusEnum.NORMAL);
        User frozen = user(1L, UserStatusEnum.FREEZE);
        ThreadContext.setCurrentUser(self);
        ThreadContext.setToken("cur-token");
        when(userMapper.updateById(any(User.class))).thenReturn(1);
        when(userMapper.selectById(1L)).thenReturn(self, frozen);

        userService.updateConfig(new UserUpdateReq());

        verify(values).set(eq("user:token:cur-token"), anyString(), eq(TOKEN_EXPIRE_HOURS), eq(TimeUnit.HOURS));
        verify(redis).delete("user:token:cur-token");
        verify(sets).remove(USER_TOKENS_KEY, "cur-token");
    }

    @Test
    void updateConfigRacingPasswordResetRevokesTheRefreshedSnapshot() {
        User self = user(1L, UserStatusEnum.NORMAL);
        User passwordChanged = user(1L, UserStatusEnum.NORMAL);
        passwordChanged.setPassword(hashpw("reset-to-123456", gensalt()));
        ThreadContext.setCurrentUser(self);
        ThreadContext.setToken("cur-token");
        when(userMapper.updateById(any(User.class))).thenReturn(1);
        when(userMapper.selectById(1L)).thenReturn(self, passwordChanged);

        userService.updateConfig(new UserUpdateReq());

        verify(redis).delete("user:token:cur-token");
        verify(sets).remove(USER_TOKENS_KEY, "cur-token");
    }

    @Test
    void updateConfigRacingAdminDemotionRevokesTheRefreshedSnapshot() {
        User adminSelf = user(1L, UserStatusEnum.NORMAL);
        adminSelf.setIsAdmin(true);
        User demoted = user(1L, UserStatusEnum.NORMAL);
        ThreadContext.setCurrentUser(adminSelf);
        ThreadContext.setToken("cur-token");
        when(userMapper.updateById(any(User.class))).thenReturn(1);
        when(userMapper.selectById(1L)).thenReturn(adminSelf, demoted);

        userService.updateConfig(new UserUpdateReq());

        verify(redis).delete("user:token:cur-token");
        verify(sets).remove(USER_TOKENS_KEY, "cur-token");
    }

    @Test
    void updateConfigRecheckIgnoresNonSensitiveChanges() {
        User self = user(1L, UserStatusEnum.NORMAL);
        User renamed = user(1L, UserStatusEnum.NORMAL);
        renamed.setName("renamed");
        ThreadContext.setCurrentUser(self);
        ThreadContext.setToken("cur-token");
        when(userMapper.updateById(any(User.class))).thenReturn(1);
        when(userMapper.selectById(1L)).thenReturn(self, renamed);

        userService.updateConfig(new UserUpdateReq());

        verify(redis, never()).delete(anyString());
        verify(sets, never()).remove(anyString(), any(String[].class));
    }

    @Test
    void resetPasswordRevokesAllTokensBeforeWritingDatabaseThenDeletesTheCode() {
        when(values.get("user:find:password:code-9")).thenReturn("1");
        when(values.get("user:find:password:temp:code-9")).thenReturn(hashpw("temp-pass", gensalt()));
        when(userMapper.selectById(1L)).thenReturn(user(1L, UserStatusEnum.NORMAL));
        when(sets.members(USER_TOKENS_KEY)).thenReturn(Set.of("tok-a"));
        when(redis.delete(anyList())).thenReturn(1L);
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        userService.resetPassword("code-9");

        InOrder order = inOrder(sets, userMapper, redis);
        order.verify(sets).members(USER_TOKENS_KEY);
        order.verify(userMapper).updateById(any(User.class));
        order.verify(sets).members(USER_TOKENS_KEY);
        order.verify(redis).delete("user:find:password:code-9");
        order.verify(redis).delete("user:find:password:temp:code-9");
        verify(redis, atLeastOnce()).delete(argThat((List<String> keys) -> keys.contains("user:token:tok-a")));
        verify(sets, atLeastOnce()).remove(eq(USER_TOKENS_KEY), any(String[].class));
    }

    @Test
    void editUserCannotChangeOwnStatusInEitherDirection() {
        User self = user(1L, UserStatusEnum.NORMAL);
        ThreadContext.setCurrentUser(self);
        stubFound(self);

        UserEditReq freezeSelf = new UserEditReq();
        freezeSelf.setUuid(TARGET_UUID);
        freezeSelf.setUserStatus(UserStatusEnum.FREEZE);
        assertEquals("A0071", assertThrows(BaseException.class, () -> userService.editUser(freezeSelf)).getCode());

        UserEditReq deactivateSelf = new UserEditReq();
        deactivateSelf.setUuid(TARGET_UUID);
        deactivateSelf.setUserStatus(UserStatusEnum.WAIT_CONFIRM);
        assertEquals("A0071", assertThrows(BaseException.class, () -> userService.editUser(deactivateSelf)).getCode());

        User frozenRow = user(1L, UserStatusEnum.FREEZE);
        User staleSnapshot = user(1L, UserStatusEnum.NORMAL);
        ThreadContext.setCurrentUser(staleSnapshot);
        stubFound(frozenRow);
        UserEditReq unfreezeSelf = new UserEditReq();
        unfreezeSelf.setUuid(TARGET_UUID);
        unfreezeSelf.setUserStatus(UserStatusEnum.NORMAL);
        assertEquals("A0071", assertThrows(BaseException.class, () -> userService.editUser(unfreezeSelf)).getCode());

        verify(userMapper, never()).updateById(any(User.class));
    }

    @Test
    void activeByUuidDoesNotTouchAnyToken() {
        stubFound(user(1L, UserStatusEnum.WAIT_CONFIRM));
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        userService.activeByUuid(TARGET_UUID);

        verify(redis, never()).delete(anyString());
        verify(redis, never()).delete(anyList());
        verify(sets, never()).add(anyString(), any(String[].class));
    }

    @Test
    void logoutWithoutSnapshotUserStillDeletesTheSnapshotKey() {
        ThreadContext.setToken("tok-1");

        userService.logout();

        verify(redis).delete("user:token:tok-1");
        verify(sets, never()).remove(anyString(), any(String[].class));
    }

    @Test
    void loginRacingPasswordChangeRejectsTheStalePasswordToken() {
        User old = user(1L, UserStatusEnum.NORMAL);
        User rotated = user(1L, UserStatusEnum.NORMAL);
        rotated.setPassword(hashpw("brand-new-pass", gensalt()));
        when(userMapper.selectList(any())).thenReturn(List.of(old));
        when(userMapper.selectOne(any())).thenReturn(old);
        when(userMapper.selectById(1L)).thenReturn(rotated);
        AtomicReference<String> issuedToken = new AtomicReference<>();
        doAnswer(invocation -> {
            String tokenKey = invocation.getArgument(0);
            issuedToken.set(tokenKey.substring("user:token:".length()));
            return null;
        }).when(values).set(anyString(), anyString(), anyLong(), any(TimeUnit.class));
        when(sets.members(USER_TOKENS_KEY)).thenAnswer(invocation -> Set.of(issuedToken.get()));

        BaseException exception = assertThrows(BaseException.class, () -> userService.login(loginReq()));
        assertEquals("A0004", exception.getCode());

        assertNotNull(issuedToken.get());
        verify(redis).delete(argThat((List<String> keys) -> keys.contains("user:token:" + issuedToken.get())));
        verify(sets, atLeastOnce()).remove(eq(USER_TOKENS_KEY), any(String[].class));
    }

    private LoginReq loginReq() {
        LoginReq req = new LoginReq();
        req.setEmail("u1@example.com");
        req.setPassword(PASSWORD);
        return req;
    }

    /**
     * 账号查询链路与签发后复查（selectById）返回同一个用户
     * <p>
     * Stubs the account lookup and the post-issuance re-check (selectById) with the same user
     */
    private void stubFound(User user) {
        when(userMapper.selectList(any())).thenReturn(List.of(user));
        when(userMapper.selectOne(any())).thenReturn(user);
        when(userMapper.selectById(user.getId())).thenReturn(user);
    }

    private User user(Long id, UserStatusEnum status) {
        User user = new User();
        user.setId(id);
        user.setUuid(TARGET_UUID);
        user.setEmail("u" + id + "@example.com");
        user.setPassword(HASHED_PASSWORD);
        user.setUserStatus(status);
        user.setIsDeleted(false);
        user.setIsAdmin(false);
        user.setQuotaByTokenDaily(1);
        user.setQuotaByTokenMonthly(1);
        user.setQuotaByRequestDaily(1);
        user.setQuotaByRequestMonthly(1);
        user.setQuotaByImageDaily(1);
        user.setQuotaByImageMonthly(1);
        return user;
    }

    private User capturedUpdate() {
        AtomicReference<User> updated = new AtomicReference<>();
        verify(userMapper).updateById(argThat((User u) -> {
            updated.set(u);
            return true;
        }));
        return updated.get();
    }

    private UserStatusEnum capturedUpdateStatus() {
        return capturedUpdate().getUserStatus();
    }
}
