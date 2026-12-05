package com.moyz.adi.common.service;

import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.SpringUtil;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * 密码规则：不少于 6 个字符且不超过 24 个字符
 * <p>
 * Password policy: at least 6 characters and at most 24 characters
 */
class PasswordPolicyTest {

    private final UserService userService = new UserService();

    @BeforeEach
    void setUp() {
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any()))
                .thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
    }

    @AfterEach
    void tearDown() {
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void shortPasswordsAreRejected() {
        BaseException exception = assertThrows(BaseException.class, () -> userService.assertPasswordPolicy("abcde"));
        assertEquals("A0072", exception.getCode());
    }

    @Test
    void sixCharsPass() {
        assertDoesNotThrow(() -> userService.assertPasswordPolicy("abcdef"));
    }

    @Test
    void twentyFourCharsPass() {
        assertDoesNotThrow(() -> userService.assertPasswordPolicy("a".repeat(24)));
    }

    @Test
    void twentyFiveCharsAreRejected() {
        BaseException exception = assertThrows(BaseException.class, () -> userService.assertPasswordPolicy("a".repeat(25)));
        assertEquals("A0073", exception.getCode());
    }

    @Test
    void twentyFourChineseCharsPass() {
        assertDoesNotThrow(() -> userService.assertPasswordPolicy("汉".repeat(24)));
    }

    @Test
    void twentyFiveChineseCharsAreRejected() {
        BaseException exception = assertThrows(BaseException.class, () -> userService.assertPasswordPolicy("汉".repeat(25)));
        assertEquals("A0073", exception.getCode());
    }

    @Test
    void blankPasswordsAreRejected() {
        for (String blank : new String[]{null, "", "   "}) {
            BaseException exception = assertThrows(BaseException.class, () -> userService.assertPasswordPolicy(blank));
            assertEquals("A0074", exception.getCode());
        }
    }
}
