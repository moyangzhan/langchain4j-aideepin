package com.moyz.adi.chat.controller;

import com.moyz.adi.common.config.GlobalExceptionHandler;
import com.moyz.adi.common.cosntant.AdiConstant;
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

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.content;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * 注册入口的参数校验：空邮箱、空密码在注解层被拦（A0002），service 不执行
 * <p>
 * Registration rejects a blank email or password at the annotation layer with A0002; the service is never invoked
 */
class AuthControllerValidationTest {

    private static final String CAPTCHA_ID = "0123456789abcdef0123456789abcdef";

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
    void blankEmailAndPasswordAreRejectedWithA0002BeforeService() throws Exception {
        mockMvc.perform(post("/auth/register")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"email\":\"\",\"password\":\"\",\"captchaId\":\"" + CAPTCHA_ID + "\",\"captchaCode\":\"1234\"}"))
                .andExpect(status().isOk())
                .andExpect(content().string(org.hamcrest.Matchers.containsString("A0002")));
        verify(userService, never()).register(any(), any(), any(), any());
    }

    /**
     * 验证码位数必须与生成端一致：HappyCaptcha 默认 5 位，曾经导致 4 位校验永远不通过。
     * <p>
     * The captcha length must match the generator: HappyCaptcha defaults to 5, which once made the 4-char rule reject every real captcha.
     */
    @Test
    void captchaCodeOfTheConfiguredLengthPassesValidation() throws Exception {
        String code = "A".repeat(AdiConstant.AUTH_CAPTCHA_LENGTH);
        when(userService.register(any(), any(), any(), any())).thenReturn("AUTH_REGISTER_EMAIL_SENT");
        mockMvc.perform(post("/auth/register")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"email\":\"u1@example.com\",\"password\":\"secret1\",\"captchaId\":\"" + CAPTCHA_ID + "\",\"captchaCode\":\"" + code + "\"}"))
                .andExpect(status().isOk())
                .andExpect(content().string(org.hamcrest.Matchers.containsString("AUTH_REGISTER_EMAIL_SENT")));
        verify(userService).register("u1@example.com", "secret1", CAPTCHA_ID, code);
    }

    @Test
    void captchaCodeLongerThanTheConfiguredLengthIsRejected() throws Exception {
        String tooLong = "A".repeat(AdiConstant.AUTH_CAPTCHA_LENGTH + 1);
        mockMvc.perform(post("/auth/register")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"email\":\"u1@example.com\",\"password\":\"secret1\",\"captchaId\":\"" + CAPTCHA_ID + "\",\"captchaCode\":\"" + tooLong + "\"}"))
                .andExpect(status().isOk())
                .andExpect(content().string(org.hamcrest.Matchers.containsString("A0002")));
        verify(userService, never()).register(any(), any(), any(), any());
    }

    private GlobalExceptionHandler advice() {
        GlobalExceptionHandler handler = new GlobalExceptionHandler();
        ReflectionTestUtils.setField(handler, "objectMapper", new ObjectMapper());
        return handler;
    }
}
