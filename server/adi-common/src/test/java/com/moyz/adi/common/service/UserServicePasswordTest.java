package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.config.AdiProperties;
import com.moyz.adi.common.dto.PasswordResetPreviewResp;
import com.moyz.adi.common.dto.UserAddReq;
import com.moyz.adi.common.dto.UserEditReq;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.enums.UserStatusEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.helper.AdiMailSender;
import com.moyz.adi.common.mapper.UserMapper;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.data.redis.core.SetOperations;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.ValueOperations;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.atLeast;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mindrot.jbcrypt.BCrypt.checkpw;
import static org.mindrot.jbcrypt.BCrypt.gensalt;
import static org.mindrot.jbcrypt.BCrypt.hashpw;

/**
 * 重置密码（方案 B：随机新密码，同一邮箱待处理期间固定复用；邮件链接指向前端确认页）与激活解冻守卫
 * Password reset (random new password, fixed while pending for the same email; the mail link points to the frontend confirmation page) and the activation freeze guard
 */
class UserServicePasswordTest {

    private static final Pattern BODY_PATTERN = Pattern.compile("temp=([0-9a-f]{16}) hours=\\d+ link=.*code=([0-9a-f]{16})$");
    private static final String FIND_KEY_PREFIX = "user:find:password:";
    private static final String TEMP_KEY_PREFIX = "user:find:password:temp:";
    private static final String LATEST_KEY_PREFIX = "user:find:password:latest:";
    private static final String ACTIVE_CODE_KEY = "auth:activeCode:code-1";
    private static final String TARGET_UUID = "target-uuid";
    private static final String EMAIL = "u1@example.com";

    private UserService userService;
    private UserMapper userMapper;
    private StringRedisTemplate redis;
    private ValueOperations<String, String> values;
    private SetOperations<String, String> sets;
    private AdiMailSender mailSender;
    private final AtomicReference<String> mailedBody = new AtomicReference<>();
    private final AtomicReference<String> mailedTemp = new AtomicReference<>();
    private final Map<String, String> redisStore = new HashMap<>();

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
        mailSender = mock(AdiMailSender.class);
        ReflectionTestUtils.setField(userService, "adiMailSender", mailSender);
        AdiProperties adiProperties = mock(AdiProperties.class);
        when(adiProperties.getFrontendUrl()).thenReturn("http://frontend.local");
        ReflectionTestUtils.setField(userService, "adiProperties", adiProperties);

        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any())).thenAnswer(invocation -> {
            String key = invocation.getArgument(0);
            if ("mail.resetPasswordBody".equals(key))
                return "temp={0} hours={1} link={2}";
            return key;
        });
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);

        // 简易 Redis 语义：set 写入、get 读取、delete 删除，供各用例断言真实键值
        when(values.get(anyString())).thenAnswer(invocation -> redisStore.get(invocation.getArgument(0)));
        doAnswer(invocation -> {
            String key = invocation.getArgument(0);
            String value = invocation.getArgument(1);
            redisStore.put(key, value);
            if (key.startsWith(TEMP_KEY_PREFIX))
                mailedTemp.set(value);
            return null;
        }).when(values).set(anyString(), anyString(), anyLong(), any(TimeUnit.class));
        doAnswer(invocation -> {
            String key = invocation.getArgument(0);
            redisStore.remove(key);
            return Boolean.TRUE;
        }).when(redis).delete(anyString());
        doAnswer(invocation -> {
            List<String> keys = invocation.getArgument(0);
            keys.forEach(redisStore::remove);
            return (long) keys.size();
        }).when(redis).delete(anyList());
    }

    @AfterEach
    void tearDown() {
        ThreadContext.unload();
        redisStore.clear();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void forgotPasswordStoresAndMailsRandomTempPassword() {
        stubAccount(user(1L, UserStatusEnum.NORMAL));
        captureMailAndTempEntries();

        userService.forgotPassword(EMAIL);

        String temp = extractTemp(mailedBody.get());
        String code = extractCode(mailedBody.get());
        assertEquals(16, temp.length());
        assertEquals(temp, mailedTemp.get());
        // 生成的临时密码必须符合项目密码规则（6~24 个字符），生成器变化时在此暴露
        assertDoesNotThrow(() -> userService.assertPasswordPolicy(temp));
        assertEquals("1", redisStore.get(FIND_KEY_PREFIX + code));
        assertEquals(temp, redisStore.get(TEMP_KEY_PREFIX + code));
        assertEquals(code, redisStore.get(LATEST_KEY_PREFIX + EMAIL));
    }

    @Test
    void mailedLinkPointsToTheFrontendConfirmationPage() {
        stubAccount(user(1L, UserStatusEnum.NORMAL));
        captureMailAndTempEntries();

        userService.forgotPassword(EMAIL);

        String code = extractCode(mailedBody.get());
        assertTrue(mailedBody.get().contains("http://frontend.local/#/password-reset?code=" + code), mailedBody.get());
        assertFalse(mailedBody.get().contains("/auth/password/reset"), mailedBody.get());
    }

    @Test
    void repeatedForgotReusesTheSameTempPasswordAndCode() {
        stubAccount(user(1L, UserStatusEnum.NORMAL));
        captureMailAndTempEntries();
        userService.forgotPassword(EMAIL);
        String firstTemp = extractTemp(mailedBody.get());
        String firstCode = extractCode(mailedBody.get());

        userService.forgotPassword(EMAIL);

        assertEquals(firstTemp, extractTemp(mailedBody.get()));
        assertEquals(firstCode, extractCode(mailedBody.get()));
        assertEquals(firstTemp, redisStore.get(TEMP_KEY_PREFIX + firstCode));
    }

    @Test
    void stalePendingCodeOfADifferentAccountIsNotReused() {
        // 账号被软删后重新注册会换 id，而 latest 键仍指向旧 id 的 code：
        // 复用会发出指向已删账号的链接，确认时必然报「重置码已过期或不存在」
        // Re-registering a soft-deleted account yields a new id while `latest` still points at the old
        // id's code; reusing it mails a link that always fails on confirmation
        stubAccount(user(1L, UserStatusEnum.NORMAL));
        captureMailAndTempEntries();
        userService.forgotPassword(EMAIL);
        String staleCode = extractCode(mailedBody.get());

        // 同一个邮箱换成了新账号（旧账号已软删）
        // The same email now belongs to a new account (the old one was soft-deleted)
        stubAccount(user(99L, UserStatusEnum.NORMAL));
        userService.forgotPassword(EMAIL);
        String freshCode = extractCode(mailedBody.get());

        assertNotEquals(staleCode, freshCode);
        assertEquals("99", redisStore.get(FIND_KEY_PREFIX + freshCode));
        assertEquals(freshCode, redisStore.get(LATEST_KEY_PREFIX + EMAIL));
    }

    @Test
    void resendingRenewsAllThreeKeysSoTheEightHourClaimStaysTrue() {
        stubAccount(user(1L, UserStatusEnum.NORMAL));
        captureMailAndTempEntries();
        userService.forgotPassword(EMAIL);
        String code = extractCode(mailedBody.get());

        userService.forgotPassword(EMAIL);

        ArgumentCaptor<String> keys = ArgumentCaptor.forClass(String.class);
        verify(values, atLeast(6)).set(keys.capture(), anyString(), eq(8L), eq(TimeUnit.HOURS));
        List<String> allKeys = keys.getAllValues();
        assertEquals(2, allKeys.stream().filter(k -> k.equals(LATEST_KEY_PREFIX + EMAIL)).count(), allKeys.toString());
        assertEquals(2, allKeys.stream().filter(k -> k.equals(FIND_KEY_PREFIX + code)).count(), allKeys.toString());
        assertEquals(2, allKeys.stream().filter(k -> k.equals(TEMP_KEY_PREFIX + code)).count(), allKeys.toString());
    }

    @Test
    void resetAppliesTheMailedTempPasswordAndClearsKeys() {
        stubAccount(user(1L, UserStatusEnum.NORMAL));
        captureMailAndTempEntries();
        userService.forgotPassword(EMAIL);
        String code = extractCode(mailedBody.get());
        String temp = extractTemp(mailedBody.get());
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        userService.resetPassword(code);

        ArgumentCaptor<User> updated = ArgumentCaptor.forClass(User.class);
        verify(userMapper).updateById(updated.capture());
        assertTrue(checkpw(temp, updated.getValue().getPassword()));
        assertFalse(redisStore.containsKey(FIND_KEY_PREFIX + code));
        assertFalse(redisStore.containsKey(TEMP_KEY_PREFIX + code));
    }

    @Test
    void resetWithUnknownCodeIsRejected() {
        BaseException exception = assertThrows(BaseException.class, () -> userService.resetPassword("no-such-code"));
        assertEquals("A0014", exception.getCode());
        verify(userMapper, never()).updateById(any(User.class));
    }

    @Test
    void previewReturnsTheAccountAndLeavesTheCodeUsable() {
        stubAccount(user(1L, UserStatusEnum.NORMAL));
        captureMailAndTempEntries();
        userService.forgotPassword(EMAIL);
        String code = extractCode(mailedBody.get());

        PasswordResetPreviewResp preview = userService.previewReset(code);

        assertEquals(EMAIL, preview.getEmail());
        // 预览不得消费 code：两个键仍在，后续确认仍可用
        assertTrue(redisStore.containsKey(FIND_KEY_PREFIX + code));
        assertTrue(redisStore.containsKey(TEMP_KEY_PREFIX + code));
        verify(userMapper, never()).updateById(any(User.class));
    }

    @Test
    void previewWithUnknownCodeIsRejected() {
        BaseException exception = assertThrows(BaseException.class, () -> userService.previewReset("no-such-code"));
        assertEquals("A0014", exception.getCode());
    }

    @Test
    void forgotPasswordRateLimitsAfterThreeRequestsPerHour() {
        stubAccount(user(1L, UserStatusEnum.NORMAL));
        when(values.increment(anyString())).thenReturn(1L, 2L, 3L, 4L);
        when(redis.expire(anyString(), anyLong(), any(TimeUnit.class))).thenReturn(true);

        userService.forgotPassword(EMAIL);
        userService.forgotPassword(EMAIL);
        userService.forgotPassword(EMAIL);
        BaseException exception = assertThrows(BaseException.class, () -> userService.forgotPassword(EMAIL));
        assertEquals("A0075", exception.getCode());
        verify(mailSender, times(3)).sendHtml(anyString(), anyString(), anyString());
    }

    @Test
    void forgotPasswordSetsCounterTtlOnlyOnce() {
        stubAccount(user(1L, UserStatusEnum.NORMAL));
        when(values.increment(anyString())).thenReturn(1L, 2L, 3L);
        when(redis.expire(anyString(), anyLong(), any(TimeUnit.class))).thenReturn(true);

        userService.forgotPassword(EMAIL);
        userService.forgotPassword(EMAIL);
        userService.forgotPassword(EMAIL);

        verify(redis, times(1)).expire(anyString(), anyLong(), any(TimeUnit.class));
    }

    @Test
    void completedResetIsNotReusedByTheNextRequest() {
        User existing = user(1L, UserStatusEnum.NORMAL);
        stubAccount(existing);
        captureMailAndTempEntries();
        userService.forgotPassword(EMAIL);
        String usedCode = extractCode(mailedBody.get());
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        userService.resetPassword(usedCode);
        assertEquals(false, redisStore.containsKey(FIND_KEY_PREFIX + usedCode));
        assertEquals(false, redisStore.containsKey(LATEST_KEY_PREFIX + EMAIL));

        userService.forgotPassword(EMAIL);
        String freshCode = extractCode(mailedBody.get());
        assertNotEquals(usedCode, freshCode);
    }

    @Test
    void resetWithUserIdKeyButMissingTempEntryIsRejected() {
        redisStore.put(FIND_KEY_PREFIX + "code-9", "1");
        redisStore.put(TEMP_KEY_PREFIX + "code-9", hashpw("temp-pass", gensalt()));
        redisStore.remove(TEMP_KEY_PREFIX + "code-9");

        BaseException exception = assertThrows(BaseException.class, () -> userService.resetPassword("code-9"));
        assertEquals("A0014", exception.getCode());
        verify(userMapper, never()).updateById(any(User.class));
        verify(redis, never()).delete(anyString());
    }

    @Test
    void resetOfSoftDeletedTargetIsRejected() {
        stubAccount(user(1L, UserStatusEnum.NORMAL));
        User deleted = user(1L, UserStatusEnum.NORMAL);
        deleted.setIsDeleted(true);
        redisStore.put(FIND_KEY_PREFIX + "code-9", "1");
        redisStore.put(TEMP_KEY_PREFIX + "code-9", hashpw("temp-pass", gensalt()));
        when(userMapper.selectById(1L)).thenReturn(deleted);

        BaseException exception = assertThrows(BaseException.class, () -> userService.resetPassword("code-9"));
        assertEquals("A0014", exception.getCode());
        verify(userMapper, never()).updateById(any(User.class));
    }

    @Test
    void activationOfAFrozenAccountIsRejectedWithoutChangingStatus() {
        User frozen = user(1L, UserStatusEnum.FREEZE);
        redisStore.put(ACTIVE_CODE_KEY, EMAIL);
        stubAccount(frozen);

        BaseException exception = assertThrows(BaseException.class, () -> userService.active("code-1"));
        assertEquals("A0070", exception.getCode());
        assertTrue(redisStore.containsKey(ACTIVE_CODE_KEY));
        verify(userMapper, never()).updateById(any(User.class));
    }

    @Test
    void activationOfAWaitingAccountActivatesIt() {
        User waiting = user(1L, UserStatusEnum.WAIT_CONFIRM);
        redisStore.put(ACTIVE_CODE_KEY, EMAIL);
        stubAccount(waiting);
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        userService.active("code-1");

        ArgumentCaptor<User> updated = ArgumentCaptor.forClass(User.class);
        verify(userMapper).updateById(updated.capture());
        assertEquals(UserStatusEnum.NORMAL, updated.getValue().getUserStatus());
        assertFalse(redisStore.containsKey(ACTIVE_CODE_KEY));
    }

    @Test
    void previewActiveReturnsTheAccountAndLeavesTheCodeUsable() {
        User waiting = user(1L, UserStatusEnum.WAIT_CONFIRM);
        redisStore.put(ACTIVE_CODE_KEY, EMAIL);
        stubAccount(waiting);

        PasswordResetPreviewResp preview = userService.previewActive("code-1");

        assertEquals(EMAIL, preview.getEmail());
        assertTrue(redisStore.containsKey(ACTIVE_CODE_KEY));
        verify(userMapper, never()).updateById(any(User.class));
    }

    @Test
    void previewActiveRejectsAnUnknownCode() {
        BaseException exception = assertThrows(BaseException.class, () -> userService.previewActive("no-such-code"));
        assertEquals("A0031", exception.getCode());
    }

    @Test
    void previewActiveRejectsAFrozenAccount() {
        redisStore.put(ACTIVE_CODE_KEY, EMAIL);
        stubAccount(user(1L, UserStatusEnum.FREEZE));

        BaseException exception = assertThrows(BaseException.class, () -> userService.previewActive("code-1"));
        assertEquals("A0070", exception.getCode());
        assertTrue(redisStore.containsKey(ACTIVE_CODE_KEY));
    }

    @Test
    void registerRejectsShortPasswordBeforeAnySideEffect() {
        redisStore.put("auth:register:captcha:captcha-1", "1234");

        BaseException exception = assertThrows(BaseException.class,
                () -> userService.register(EMAIL, "abc", "captcha-1", "1234"));
        assertEquals("A0072", exception.getCode());
        verify(mailSender, never()).send(anyString(), anyString(), anyString());
        verify(mailSender, never()).sendHtml(anyString(), anyString(), anyString());
        verify(userMapper, never()).insert(any(User.class));
    }

    @Test
    void modifyPasswordRejectsShortPassword() {
        User self = user(1L, UserStatusEnum.NORMAL);
        self.setPassword(hashpw("old-pass", gensalt()));
        ThreadContext.setCurrentUser(self);

        BaseException exception = assertThrows(BaseException.class,
                () -> userService.modifyPassword("old-pass", "abc"));
        assertEquals("A0072", exception.getCode());
        verify(userMapper, never()).updateById(any(User.class));
    }

    @Test
    void addUserRejectsShortPassword() {
        when(userMapper.selectOne(any())).thenReturn(null);

        UserAddReq req = new UserAddReq();
        req.setEmail("new@example.com");
        req.setPassword("abc");
        BaseException exception = assertThrows(BaseException.class, () -> userService.addUser(req));
        assertEquals("A0072", exception.getCode());
        verify(userMapper, never()).insert(any(User.class));
    }

    @Test
    void editUserRejectsShortPasswordWithoutAnySideEffect() {
        User admin = user(9L, UserStatusEnum.NORMAL);
        admin.setIsAdmin(true);
        ThreadContext.setCurrentUser(admin);
        stubAccount(user(1L, UserStatusEnum.NORMAL));
        UserEditReq req = new UserEditReq();
        req.setUuid(TARGET_UUID);
        req.setPassword("abc");

        BaseException exception = assertThrows(BaseException.class, () -> userService.editUser(req));
        assertEquals("A0072", exception.getCode());
        verify(sets, never()).members(anyString());
        verify(userMapper, never()).updateById(any(User.class));
    }

    @Test
    void editUserAcceptsCompliantPasswordAndWritesItsHash() {
        ThreadContext.setCurrentUser(user(9L, UserStatusEnum.NORMAL));
        stubAccount(user(1L, UserStatusEnum.NORMAL));
        when(userMapper.updateById(any(User.class))).thenReturn(1);

        UserEditReq req = new UserEditReq();
        req.setUuid(TARGET_UUID);
        req.setPassword("compliant-pass");
        userService.editUser(req);

        ArgumentCaptor<User> updated = ArgumentCaptor.forClass(User.class);
        verify(userMapper).updateById(updated.capture());
        assertTrue(checkpw("compliant-pass", updated.getValue().getPassword()));
    }

    @Test
    void modifyPasswordChecksOldPasswordBeforeNewPolicy() {
        User self = user(1L, UserStatusEnum.NORMAL);
        self.setPassword(hashpw("old-pass", gensalt()));
        ThreadContext.setCurrentUser(self);

        BaseException exception = assertThrows(BaseException.class,
                () -> userService.modifyPassword("wrong-pass", "abc"));
        assertEquals("A0032", exception.getCode());
        verify(userMapper, never()).updateById(any(User.class));
    }

    @Test
    void loginAcceptsExistingPasswordLongerThan24Chars() {
        String longExisting = "a".repeat(30);
        User existing = user(1L, UserStatusEnum.NORMAL);
        existing.setPassword(hashpw(longExisting, gensalt()));
        stubAccount(existing);

        com.moyz.adi.common.dto.LoginReq req = new com.moyz.adi.common.dto.LoginReq();
        req.setEmail(EMAIL);
        req.setPassword(longExisting);

        assertNotNull(userService.login(req).getToken());
        verify(userMapper, never()).updateById(any(User.class));
    }

    private String extractTemp(String body) {
        return matchBody(body).group(1);
    }

    private String extractCode(String body) {
        return matchBody(body).group(2);
    }

    private Matcher matchBody(String body) {
        Matcher matcher = BODY_PATTERN.matcher(body);
        assertTrue(matcher.matches(), "unexpected mail body: " + body);
        return matcher;
    }

    private void captureMailAndTempEntries() {
        doAnswer(invocation -> {
            mailedBody.set(invocation.getArgument(1));
            return null;
        }).when(mailSender).sendHtml(anyString(), anyString(), anyString());
        doAnswer(invocation -> {
            String key = invocation.getArgument(0);
            String value = invocation.getArgument(1);
            redisStore.put(key, value);
            if (key.startsWith(TEMP_KEY_PREFIX))
                mailedTemp.set(value);
            return null;
        }).when(values).set(anyString(), anyString(), anyLong(), any(TimeUnit.class));
    }

    private void stubAccount(User user) {
        when(userMapper.selectList(any())).thenReturn(List.of(user));
        when(userMapper.selectOne(any())).thenReturn(user);
        when(userMapper.selectById(user.getId())).thenReturn(user);
    }

    private User user(Long id, UserStatusEnum status) {
        User user = new User();
        user.setId(id);
        user.setEmail(EMAIL);
        user.setPassword(hashpw("old-pass", gensalt()));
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
}
