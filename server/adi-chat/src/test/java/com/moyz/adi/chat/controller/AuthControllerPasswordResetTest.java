package com.moyz.adi.chat.controller;

import com.moyz.adi.common.base.ResponseWrapper;
import com.moyz.adi.common.config.AdiProperties;
import com.moyz.adi.common.config.GlobalExceptionHandler;
import com.moyz.adi.common.dto.PasswordResetPreviewResp;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.service.UserService;
import com.moyz.adi.common.util.SpringUtil;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;
import tools.jackson.databind.ObjectMapper;

import java.nio.charset.StandardCharsets;

import static org.hamcrest.Matchers.containsString;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.get;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.content;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.redirectedUrl;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * 重置密码链接只做跳转，绝不改密码；必须由用户在前端确认页点击后才执行 POST。
 * 钉住「邮箱网关预访问不会提前重置密码」这一条。
 * <p>
 * The reset link only redirects and never touches the password; only an explicit POST from the confirmation page applies the reset.
 * Pins that a mail-gateway prefetch cannot reset the password on the user's behalf.
 */
class AuthControllerPasswordResetTest {

    private static final String CODE = "0123456789abcdef";

    private MockMvc mockMvc;
    private UserService userService;
    private AuthController controller;

    @BeforeEach
    void setUp() {
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any()))
                .thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);

        controller = new AuthController();
        userService = mock(UserService.class);
        ReflectionTestUtils.setField(controller, "userService", userService);
        AdiProperties adiProperties = mock(AdiProperties.class);
        when(adiProperties.getFrontendUrl()).thenReturn("http://frontend.local");
        ReflectionTestUtils.setField(controller, "adiProperties", adiProperties);
        mockMvc = MockMvcBuilders.standaloneSetup(controller)
                .setControllerAdvice(advice())
                .build();
    }

    @AfterEach
    void tearDown() {
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void getLinkRedirectsToConfirmationPageWithoutResetting() throws Exception {
        mockMvc.perform(get("/auth/password/reset").param("code", CODE))
                .andExpect(status().is3xxRedirection())
                .andExpect(redirectedUrl("http://frontend.local/#/password-reset?code=" + CODE));
        verify(userService, never()).resetPassword(any());
    }

    /**
     * 生产环境挂了 ResponseWrapper（ResponseBodyAdvice），确认 302 不被它改写成 200 JSON。
     * Production wires ResponseWrapper (a ResponseBodyAdvice); pin that it does not turn the 302 into a 200 JSON body.
     */
    @Test
    void getLinkStillRedirectsWithTheResponseWrapperInstalled() throws Exception {
        mockMvc = MockMvcBuilders.standaloneSetup(controller)
                .setControllerAdvice(advice(), new ResponseWrapper())
                .build();

        mockMvc.perform(get("/auth/password/reset").param("code", CODE))
                .andExpect(status().is3xxRedirection())
                .andExpect(redirectedUrl("http://frontend.local/#/password-reset?code=" + CODE));
        verify(userService, never()).resetPassword(any());
    }

    @Test
    void postAppliesTheResetAndReturnsTheDoneMessage() throws Exception {
        mockMvc.perform(post("/auth/password/reset").param("code", CODE))
                .andExpect(status().isOk())
                .andExpect(content().string(containsString("AUTH_RESET_DONE")));
        verify(userService).resetPassword(CODE);
    }

    @Test
    void previewReturnsTheAccountWithoutConsumingTheCode() throws Exception {
        PasswordResetPreviewResp preview = new PasswordResetPreviewResp();
        preview.setName("Alice");
        preview.setEmail("alice@example.com");
        when(userService.previewReset(CODE)).thenReturn(preview);

        String body = mockMvc.perform(get("/auth/password/reset/preview").param("code", CODE))
                .andExpect(status().isOk())
                .andReturn().getResponse().getContentAsString(StandardCharsets.UTF_8);

        assertTrue(body.contains("Alice"), body);
        assertTrue(body.contains("alice@example.com"), body);
        verify(userService).previewReset(CODE);
        verify(userService, never()).resetPassword(any());
    }

    @Test
    void previewOfAnUnknownCodeReportsTheResetCodeError() throws Exception {
        BaseException expired = new BaseException(ErrorEnum.A_FIND_PASSWORD_CODE_ERROR);
        when(userService.previewReset(CODE)).thenThrow(expired);

        mockMvc.perform(get("/auth/password/reset/preview").param("code", CODE))
                .andExpect(status().isOk())
                .andExpect(content().string(containsString("A0014")));
        verify(userService, never()).resetPassword(any());
    }

    @Test
    void activePreviewReturnsTheAccountWithoutConsumingTheCode() throws Exception {
        PasswordResetPreviewResp preview = new PasswordResetPreviewResp();
        preview.setName("Bob");
        preview.setEmail("bob@example.com");
        when(userService.previewActive(CODE)).thenReturn(preview);

        String body = mockMvc.perform(get("/auth/active/preview").param("code", CODE))
                .andExpect(status().isOk())
                .andReturn().getResponse().getContentAsString(StandardCharsets.UTF_8);

        assertTrue(body.contains("Bob"), body);
        assertTrue(body.contains("bob@example.com"), body);
        verify(userService).previewActive(CODE);
        verify(userService, never()).active(any());
    }

    @Test
    void activePreviewOfAnUnknownCodeReportsTheCodeError() throws Exception {
        BaseException invalid = new BaseException(ErrorEnum.A_ACTIVE_CODE_INVALID);
        when(userService.previewActive(CODE)).thenThrow(invalid);

        mockMvc.perform(get("/auth/active/preview").param("code", CODE))
                .andExpect(status().isOk())
                .andExpect(content().string(containsString("A0031")));
        verify(userService, never()).active(any());
    }

    /**
     * 前端读的是 result.data，必须确认生产包装后消息落在 JSON 的 data 字段上。
     * The frontend reads result.data, so pin that the wrapper puts the message in the JSON data field.
     */
    @Test
    void postResponseWrapsTheMessageInTheDataField() throws Exception {
        mockMvc = MockMvcBuilders.standaloneSetup(controller)
                .setControllerAdvice(advice(), new ResponseWrapper())
                .build();

        String body = mockMvc.perform(post("/auth/password/reset").param("code", CODE))
                .andExpect(status().isOk())
                .andReturn().getResponse().getContentAsString(StandardCharsets.UTF_8);

        assertTrue(body.contains("\"success\":true"), body);
        assertTrue(body.contains("\"data\":\"AUTH_RESET_DONE\""), body);
        verify(userService).resetPassword(CODE);
    }

    @Test
    void expiredOrUnknownCodeIsReportedToTheConfirmationPage() throws Exception {
        BaseException expired = new BaseException(ErrorEnum.A_FIND_PASSWORD_CODE_ERROR);
        doThrow(expired).when(userService).resetPassword(CODE);

        mockMvc.perform(post("/auth/password/reset").param("code", CODE))
                .andExpect(status().isOk())
                .andExpect(content().string(containsString("A0014")));
    }

    private GlobalExceptionHandler advice() {
        GlobalExceptionHandler handler = new GlobalExceptionHandler();
        ReflectionTestUtils.setField(handler, "objectMapper", new ObjectMapper());
        return handler;
    }
}
