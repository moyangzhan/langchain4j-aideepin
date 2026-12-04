package com.moyz.adi.chat.controller;

import com.moyz.adi.common.config.AdiProperties;
import com.moyz.adi.common.config.GlobalExceptionHandler;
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
import org.springframework.validation.beanvalidation.LocalValidatorFactoryBean;
import org.springframework.web.method.annotation.HandlerMethodValidationException;
import tools.jackson.databind.ObjectMapper;

import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.get;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.post;

/**
 * AuthController 不带类级 @Validated 时，@RequestParam 约束仍由 Spring Framework 内置的方法校验拦截。
 * 钉住这个前提，防止有人以为参数校验依赖类级注解而把它加回来，或反过来删掉注解后失去校验。
 * <p>
 * With no class-level @Validated, @RequestParam constraints are still enforced by Spring Framework's built-in
 * method validation. Pins that premise so nobody re-adds the class-level annotation believing it is required,
 * and so nobody removes validation believing it disappears with the annotation.
 */
class AuthControllerParameterValidationTest {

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
        AdiProperties adiProperties = mock(AdiProperties.class);
        when(adiProperties.getFrontendUrl()).thenReturn("http://frontend.local");
        ReflectionTestUtils.setField(controller, "adiProperties", adiProperties);

        LocalValidatorFactoryBean validator = new LocalValidatorFactoryBean();
        validator.afterPropertiesSet();
        GlobalExceptionHandler handler = new GlobalExceptionHandler();
        ReflectionTestUtils.setField(handler, "objectMapper", new ObjectMapper());
        mockMvc = MockMvcBuilders.standaloneSetup(controller)
                .setValidator(validator)
                .setControllerAdvice(handler)
                .build();
    }

    @AfterEach
    void tearDown() {
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void blankRequestParamIsRejectedByTheFrameworkWithoutClassLevelValidated() throws Exception {
        mockMvc.perform(get("/auth/password/reset/preview").param("code", ""))
                .andDo(result -> assertInstanceOf(HandlerMethodValidationException.class, result.getResolvedException()));
        verify(userService, never()).previewReset(any());
    }

    @Test
    void validRequestParamReachesTheService() throws Exception {
        mockMvc.perform(get("/auth/password/reset/preview").param("code", "abc"))
                .andDo(result -> verify(userService).previewReset("abc"));
    }

    @Test
    void blankRequestParamOnPostIsAlsoRejected() throws Exception {
        mockMvc.perform(post("/auth/password/reset").param("code", ""))
                .andDo(result -> assertInstanceOf(HandlerMethodValidationException.class, result.getResolvedException()));
        verify(userService, never()).resetPassword(any());
    }

    @Test
    void captchaIdShorterThanThirtyTwoIsRejectedOnTheCaptchaEndpoint() throws Exception {
        mockMvc.perform(get("/auth/register/captcha").param("captchaId", "short"))
                .andDo(result -> assertInstanceOf(HandlerMethodValidationException.class, result.getResolvedException()));
    }
}
