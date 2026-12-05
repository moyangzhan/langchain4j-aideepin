package com.moyz.adi.chat.controller;

import com.moyz.adi.common.config.GlobalExceptionHandler;
import com.moyz.adi.common.dto.LoginResp;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.service.UserService;
import com.moyz.adi.common.util.SpringUtil;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.http.MediaType;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;
import tools.jackson.databind.ObjectMapper;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.content;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.cookie;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.header;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * 登录不泄露密码规则：空密码被注解拦截；太短或太长的错误密码只回「账号或密码错误」，响应中不含任何长度相关文案。
 * <p>
 * Login must not leak the password policy: a blank password is rejected by the annotation layer, while wrong passwords of any length only ever receive A_LOGIN_ERROR — never length wording.
 */
class AuthControllerLoginTest {

    private MockMvc mockMvc;
    private UserService userService;

    @BeforeEach
    void setUp() {
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any()))
                .thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);

        AuthController controller = new AuthController();
        userService = mock(UserService.class);
        ReflectionTestUtils.setField(controller, "userService", userService);
        mockMvc = MockMvcBuilders.standaloneSetup(controller)
                .setControllerAdvice(advice())
                .build();
    }

    @AfterEach
    void tearDown() {
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void blankLoginPasswordIsRejectedWithA0002() throws Exception {
        mockMvc.perform(post("/auth/login")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"email\":\"u1@example.com\",\"password\":\"\"}"))
                .andExpect(status().isOk())
                .andExpect(content().string(org.hamcrest.Matchers.containsString("A0002")));
    }

    @Test
    void tooShortWrongPasswordOnlyLeaksLoginError() throws Exception {
        assertLoginErrorWithoutPolicyWording("abc");
    }

    @Test
    void overlongWrongPasswordOnlyLeaksLoginError() throws Exception {
        assertLoginErrorWithoutPolicyWording("a".repeat(100));
    }

    @Test
    void successfulLoginOnlyReturnsTokenInBody() throws Exception {
        LoginResp loginResp = new LoginResp();
        loginResp.setToken("token-in-body");
        when(userService.login(any())).thenReturn(loginResp);

        mockMvc.perform(post("/auth/login")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"email\":\"u1@example.com\",\"password\":\"secret1\"}"))
                .andExpect(status().isOk())
                .andExpect(header().doesNotExist("Authorization"))
                .andExpect(cookie().doesNotExist("Authorization"))
                .andExpect(content().string(org.hamcrest.Matchers.containsString("token-in-body")));
    }

    private void assertLoginErrorWithoutPolicyWording(String password) throws Exception {
        BaseException loginError = new BaseException(ErrorEnum.A_LOGIN_ERROR);
        when(userService.login(any())).thenThrow(loginError);

        String body = mockMvc.perform(post("/auth/login")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"email\":\"u1@example.com\",\"password\":\"" + password + "\"}"))
                .andExpect(status().isOk())
                .andExpect(content().string(org.hamcrest.Matchers.containsString("A0004")))
                .andReturn().getResponse().getContentAsString(java.nio.charset.StandardCharsets.UTF_8);

        assertFalse(body.contains("A0072"), body);
        assertFalse(body.contains("A0073"), body);
        assertFalse(body.contains("密码至少"), body);
        assertFalse(body.contains("72"), body);
    }

    private GlobalExceptionHandler advice() {
        GlobalExceptionHandler handler = new GlobalExceptionHandler();
        ReflectionTestUtils.setField(handler, "objectMapper", new ObjectMapper());
        return handler;
    }
}
