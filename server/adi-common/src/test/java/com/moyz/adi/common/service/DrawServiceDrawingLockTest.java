package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.cosntant.RedisKeyConstant;
import com.moyz.adi.common.entity.Draw;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.helper.QuotaHelper;
import com.moyz.adi.common.helper.RateLimitHelper;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.ValueOperations;
import org.springframework.test.util.ReflectionTestUtils;

import java.text.MessageFormat;
import java.time.Duration;
import java.util.concurrent.CompletableFuture;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * The one-drawing lock used to be written only inside the asynchronous {@code createFromRemote},
 * so concurrent requests all read an empty key in {@code check()} and passed together.
 * {@code check()} now owns the whole lock lifecycle: it acquires the key atomically with
 * {@code setIfAbsent}, and releases it when the asynchronous task handed back by the callback
 * completes, or immediately when a check or the callback fails.
 */
class DrawServiceDrawingLockTest {

    private static final long USER_ID = 42L;
    private static final String LOCK_KEY = MessageFormat.format(RedisKeyConstant.USER_DRAWING, USER_ID);

    private DrawService drawService;
    private StringRedisTemplate stringRedisTemplate;
    @SuppressWarnings("unchecked")
    private final ValueOperations<String, String> valueOps = mock(ValueOperations.class);
    private RateLimitHelper rateLimitHelper;
    private QuotaHelper quotaHelper;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), Draw.class);
        drawService = new DrawService();
        stringRedisTemplate = mock(StringRedisTemplate.class);
        rateLimitHelper = mock(RateLimitHelper.class);
        quotaHelper = mock(QuotaHelper.class);
        ReflectionTestUtils.setField(drawService, "entityClass", Draw.class);
        ReflectionTestUtils.setField(drawService, "stringRedisTemplate", stringRedisTemplate);
        ReflectionTestUtils.setField(drawService, "rateLimitHelper", rateLimitHelper);
        ReflectionTestUtils.setField(drawService, "quotaHelper", quotaHelper);
        when(stringRedisTemplate.opsForValue()).thenReturn(valueOps);

        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any()))
                .thenAnswer(invocation -> invocation.getArgument(0));
        when(messageSource.getMessage(any(String.class), any(), any(), any()))
                .thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
    }

    @AfterEach
    void tearDown() {
        ThreadContext.unload();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void checkAcquiresTheDrawingLockAtomicallyAndCountsTheRequestSynchronously() {
        when(valueOps.setIfAbsent(LOCK_KEY, "1", Duration.ofSeconds(30))).thenReturn(Boolean.TRUE);
        when(rateLimitHelper.checkRequestTimes(any(String.class), any())).thenReturn(true);
        when(quotaHelper.checkImageQuota(any(User.class), anyBoolean())).thenReturn(null);
        ThreadContext.setCurrentUser(user());

        drawService.check(() -> CompletableFuture.completedFuture(null));

        verify(valueOps).setIfAbsent(LOCK_KEY, "1", Duration.ofSeconds(30));
        verify(rateLimitHelper).increaseRequestTimes(any(String.class), any());
    }

    @Test
    void checkRejectsWhileADrawingIsAlreadyRunning() {
        when(valueOps.setIfAbsent(LOCK_KEY, "1", Duration.ofSeconds(30))).thenReturn(Boolean.FALSE);
        ThreadContext.setCurrentUser(user());

        BaseException exception = assertThrows(BaseException.class,
                () -> drawService.check(() -> CompletableFuture.completedFuture(null)));

        assertEquals("A0012", exception.getCode());
        verify(rateLimitHelper, never()).checkRequestTimes(any(String.class), any());
    }

    @Test
    void checkReleasesTheLockWhenALaterCheckRejects() {
        when(valueOps.setIfAbsent(LOCK_KEY, "1", Duration.ofSeconds(30))).thenReturn(Boolean.TRUE);
        when(rateLimitHelper.checkRequestTimes(any(String.class), any())).thenReturn(true);
        when(quotaHelper.checkImageQuota(any(User.class), anyBoolean())).thenReturn(ErrorEnum.B_DAILY_QUOTA_USED);
        ThreadContext.setCurrentUser(user());

        BaseException exception = assertThrows(BaseException.class,
                () -> drawService.check(() -> CompletableFuture.completedFuture(null)));

        assertEquals("B0006", exception.getCode());
        verify(stringRedisTemplate).delete(LOCK_KEY);
    }

    @Test
    void checkReleasesTheLockWhenTheCallbackFails() {
        when(valueOps.setIfAbsent(LOCK_KEY, "1", Duration.ofSeconds(30))).thenReturn(Boolean.TRUE);
        when(rateLimitHelper.checkRequestTimes(any(String.class), any())).thenReturn(true);
        when(quotaHelper.checkImageQuota(any(User.class), anyBoolean())).thenReturn(null);
        ThreadContext.setCurrentUser(user());
        BaseException taskError = new BaseException(ErrorEnum.A_PARAMS_ERROR);

        assertThrows(BaseException.class,
                () -> drawService.check(() -> {
                    throw taskError;
                }));

        verify(stringRedisTemplate).delete(LOCK_KEY);
    }

    @Test
    void checkReleasesTheLockWhenTheAsynchronousTaskCompletes() {
        when(valueOps.setIfAbsent(LOCK_KEY, "1", Duration.ofSeconds(30))).thenReturn(Boolean.TRUE);
        when(rateLimitHelper.checkRequestTimes(any(String.class), any())).thenReturn(true);
        when(quotaHelper.checkImageQuota(any(User.class), anyBoolean())).thenReturn(null);
        ThreadContext.setCurrentUser(user());

        drawService.check(() -> CompletableFuture.completedFuture(null));

        verify(stringRedisTemplate).delete(LOCK_KEY);
    }

    @Test
    void checkReleasesTheLockWhenTheAsynchronousTaskFails() {
        when(valueOps.setIfAbsent(LOCK_KEY, "1", Duration.ofSeconds(30))).thenReturn(Boolean.TRUE);
        when(rateLimitHelper.checkRequestTimes(any(String.class), any())).thenReturn(true);
        when(quotaHelper.checkImageQuota(any(User.class), anyBoolean())).thenReturn(null);
        ThreadContext.setCurrentUser(user());
        CompletableFuture<Void> failed = new CompletableFuture<>();
        failed.completeExceptionally(new IllegalStateException("model down"));

        drawService.check(() -> failed);

        verify(stringRedisTemplate).delete(LOCK_KEY);
    }

    private User user() {
        User user = new User();
        user.setId(USER_ID);
        user.setIsAdmin(false);
        user.setName("user-" + USER_ID);
        return user;
    }
}
