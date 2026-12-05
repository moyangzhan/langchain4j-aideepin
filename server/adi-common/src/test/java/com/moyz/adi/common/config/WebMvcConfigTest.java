package com.moyz.adi.common.config;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import com.moyz.adi.common.enums.SegmentModeEnum;
import com.moyz.adi.common.interceptor.AdminAuthInterceptor;
import org.junit.jupiter.api.Test;
import org.slf4j.LoggerFactory;
import org.springframework.boot.context.properties.bind.Bindable;
import org.springframework.boot.context.properties.bind.Binder;
import org.springframework.boot.context.properties.source.ConfigurationPropertySources;
import org.springframework.core.convert.ConversionFailedException;
import org.springframework.core.env.StandardEnvironment;
import org.springframework.core.env.SystemEnvironmentPropertySource;
import org.springframework.format.support.DefaultFormattingConversionService;
import org.springframework.http.converter.ByteArrayHttpMessageConverter;
import org.springframework.http.converter.HttpMessageConverter;
import org.springframework.http.converter.HttpMessageConverters;
import org.springframework.http.converter.ResourceHttpMessageConverter;
import org.springframework.http.converter.StringHttpMessageConverter;
import org.springframework.http.converter.json.JacksonJsonHttpMessageConverter;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.RestController;
import org.springframework.web.cors.CorsConfiguration;
import org.springframework.web.cors.UrlBasedCorsConfigurationSource;
import org.springframework.web.filter.CorsFilter;
import org.springframework.web.servlet.config.annotation.CorsRegistry;
import org.springframework.web.servlet.config.annotation.InterceptorRegistration;
import org.springframework.web.servlet.config.annotation.InterceptorRegistry;
import tools.jackson.databind.json.JsonMapper;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.options;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.header;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

class WebMvcConfigTest {

    @Test
    void segmentModeConverterBindsByValueCaseInsensitively() {
        DefaultFormattingConversionService service = new DefaultFormattingConversionService();
        new WebMvcConfig().addFormatters(service);

        assertEquals(SegmentModeEnum.QA, service.convert("qa", SegmentModeEnum.class));
        assertEquals(SegmentModeEnum.TEXT, service.convert("text", SegmentModeEnum.class));
        assertEquals(SegmentModeEnum.PARENT_CHILD, service.convert("parent_child", SegmentModeEnum.class));
        assertEquals(SegmentModeEnum.TEXT, service.convert("TEXT", SegmentModeEnum.class));
    }

    @Test
    void segmentModeConverterRejectsUnknownValue() {
        DefaultFormattingConversionService service = new DefaultFormattingConversionService();
        new WebMvcConfig().addFormatters(service);

        assertThrows(ConversionFailedException.class, () -> service.convert("bogus", SegmentModeEnum.class));
    }

    /**
     * converter 配置契约：String 槽位必须是 UTF-8（SSE 字符串数据经此序列化，ISO-8859-1 会把
     * 非 Latin-1 字符写成 "?"）、JSON 槽位是项目的 JsonMapper、默认集（ByteArray/Resource 等）
     * 保持注册不被整体替换。按 WebMvcConfigurationSupport 的真实调用序组装 builder。
     */
    @Test
    void converterSlotsPinUtf8StringProjectJsonMapperAndDefaultSet() {
        WebMvcConfig config = new WebMvcConfig();
        ReflectionTestUtils.setField(config, "jsonMapper", JsonMapper.builder().build());

        HttpMessageConverters.ServerBuilder builder = HttpMessageConverters.forServer().registerDefaults();
        config.configureMessageConverters(builder);

        List<HttpMessageConverter<?>> converters = new ArrayList<>();
        builder.build().forEach(converters::add);

        List<HttpMessageConverter<?>> stringSlots = converters.stream()
                .filter(StringHttpMessageConverter.class::isInstance)
                .toList();
        assertEquals(1, stringSlots.size());
        StringHttpMessageConverter stringConverter = (StringHttpMessageConverter) stringSlots.getFirst();
        assertEquals(StandardCharsets.UTF_8, stringConverter.getDefaultCharset());

        assertTrue(converters.stream().anyMatch(JacksonJsonHttpMessageConverter.class::isInstance));
        assertTrue(converters.stream().anyMatch(ByteArrayHttpMessageConverter.class::isInstance));
        assertTrue(converters.stream().anyMatch(ResourceHttpMessageConverter.class::isInstance));
    }

    /**
     * 拦截器注册契约：AdminAuthInterceptor 必须注册，且不配任何 path pattern——
     * 包判定是唯一依据，加 pattern 会把覆盖面重新绑回 URL。
     */
    @Test
    void registersAdminAuthInterceptorWithoutPathPatterns() {
        WebMvcConfig config = new WebMvcConfig();
        AdminAuthInterceptor interceptor = new AdminAuthInterceptor();
        ReflectionTestUtils.setField(config, "adminAuthInterceptor", interceptor);
        InterceptorRegistry registry = mock(InterceptorRegistry.class);
        InterceptorRegistration registration = mock(InterceptorRegistration.class);
        when(registry.addInterceptor(any())).thenReturn(registration);

        config.addInterceptors(registry);

        verify(registry).addInterceptor(interceptor);
        verifyNoInteractions(registration);
    }

    @Test
    void corsDefaultsToAllOriginsAndLogsWarning() {
        WebMvcConfig config = new WebMvcConfig();
        ReflectionTestUtils.setField(config, "adiProperties", adiPropertiesWithOrigins());
        TestCorsRegistry registry = new TestCorsRegistry();

        ListAppender<ILoggingEvent> logs = new ListAppender<>();
        logs.start();
        Logger logger = (Logger) LoggerFactory.getLogger(WebMvcConfig.class);
        logger.addAppender(logs);
        try {
            config.addCorsMappings(registry);
        } finally {
            logger.detachAppender(logs);
            logs.stop();
        }

        CorsConfiguration cors = registry.configurations().get("/**");
        assertNotNull(cors);
        assertEquals(List.of("*"), cors.getAllowedOrigins());
        assertTrue(logs.list.stream().anyMatch(event -> event.getLevel() == Level.WARN
                && event.getFormattedMessage().contains("all origins are allowed")));
    }

    @Test
    void corsAllowsOnlyConfiguredOrigins() {
        CorsConfiguration cors = corsConfiguration("https://app.example.com");

        assertEquals(List.of("https://app.example.com"), cors.getAllowedOrigins());
        assertEquals("https://app.example.com", cors.checkOrigin("https://app.example.com"));
        assertNull(cors.checkOrigin("https://evil.example"));
        assertNull(cors.checkOrigin("https://app.example.com.evil.net"));
    }

    @Test
    void corsOriginsBindFromEnvironmentVariableAsCommaSeparatedList() {
        AdiProperties properties = corsPropertiesFromEnvironment(
                "https://a.example.com,https://b.example.com");

        assertEquals(List.of("https://a.example.com", "https://b.example.com"),
                properties.getCors().getAllowedOrigins());
    }

    @Test
    void emptyCorsOriginsEnvironmentVariableBindsEmptyList() {
        AdiProperties properties = corsPropertiesFromEnvironment("");

        assertTrue(properties.getCors().getAllowedOrigins().isEmpty());
    }

    @Test
    void corsPreflightAllowsConfiguredOriginAndRejectsUnknownOrigin() throws Exception {
        UrlBasedCorsConfigurationSource source = new UrlBasedCorsConfigurationSource();
        source.registerCorsConfiguration("/**", corsConfiguration("https://app.example.com"));
        MockMvc mockMvc = MockMvcBuilders.standaloneSetup(new PingController())
                .addFilters(new CorsFilter(source))
                .build();

        mockMvc.perform(options("/ping")
                        .header("Origin", "https://app.example.com")
                        .header("Access-Control-Request-Method", "GET"))
                .andExpect(status().isOk())
                .andExpect(header().string("Access-Control-Allow-Origin", "https://app.example.com"));

        mockMvc.perform(options("/ping")
                        .header("Origin", "https://evil.example")
                        .header("Access-Control-Request-Method", "GET"))
                .andExpect(status().isForbidden());
    }

    private static CorsConfiguration corsConfiguration(String... origins) {
        WebMvcConfig config = new WebMvcConfig();
        ReflectionTestUtils.setField(config, "adiProperties", adiPropertiesWithOrigins(origins));
        TestCorsRegistry registry = new TestCorsRegistry();
        config.addCorsMappings(registry);
        return registry.configurations().get("/**");
    }

    private static AdiProperties adiPropertiesWithOrigins(String... origins) {
        AdiProperties adiProperties = new AdiProperties();
        AdiProperties.Cors cors = new AdiProperties.Cors();
        cors.setAllowedOrigins(List.of(origins));
        adiProperties.setCors(cors);
        return adiProperties;
    }

    private static AdiProperties corsPropertiesFromEnvironment(String origins) {
        StandardEnvironment environment = new StandardEnvironment();
        environment.getPropertySources().addFirst(new SystemEnvironmentPropertySource(
                StandardEnvironment.SYSTEM_ENVIRONMENT_PROPERTY_SOURCE_NAME,
                Map.of("ADI_CORS_ALLOWED_ORIGINS", origins)));
        ConfigurationPropertySources.attach(environment);
        return Binder.get(environment)
                .bind("adi", Bindable.of(AdiProperties.class))
                .get();
    }

    @RestController
    static class PingController {
        @GetMapping("/ping")
        String ping() {
            return "pong";
        }
    }

    private static class TestCorsRegistry extends CorsRegistry {
        Map<String, CorsConfiguration> configurations() {
            return super.getCorsConfigurations();
        }
    }
}
