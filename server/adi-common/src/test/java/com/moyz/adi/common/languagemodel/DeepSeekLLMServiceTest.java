package com.moyz.adi.common.languagemodel;

import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.entity.AiModel;
import com.moyz.adi.common.entity.ModelPlatform;
import com.moyz.adi.common.util.LocalCache;
import dev.langchain4j.agent.tool.ToolSpecification;
import dev.langchain4j.model.chat.request.ChatRequestParameters;
import dev.langchain4j.model.openai.OpenAiChatRequestParameters;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static com.moyz.adi.common.cosntant.AdiConstant.CustomChatRequestParameterKeys.ENABLE_THINKING;
import static com.moyz.adi.common.cosntant.AdiConstant.CustomChatRequestParameterKeys.ENABLE_WEB_SEARCH;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * 对 {@link DeepSeekLLMService#doCreateChatRequestParameters} 的参数转换行为进行验证
 * <p>
 * Verifies the request parameter conversion of {@link DeepSeekLLMService}.
 */
class DeepSeekLLMServiceTest {

    private static final String TTS_SETTING_KEY = AdiConstant.SysConfigKey.TTS_SETTING;

    private DeepSeekLLMService service;

    @BeforeEach
    void setUp() {
        LocalCache.CONFIGS.put(TTS_SETTING_KEY, "{}");
        AiModel aiModel = new AiModel();
        aiModel.setName("deepseek-flash");
        aiModel.setMaxInputTokens(980000);
        ModelPlatform platform = new ModelPlatform();
        platform.setName("deepseek");
        service = new DeepSeekLLMService(aiModel, platform);
    }

    @AfterEach
    void tearDown() {
        LocalCache.CONFIGS.remove(TTS_SETTING_KEY);
    }

    @Test
    void injectsWebSearchToolsWhenEnabledWithoutMcpTools() {
        Map<String, Object> customParameters = new HashMap<>();
        customParameters.put(ENABLE_WEB_SEARCH, true);

        OpenAiChatRequestParameters parameters = openAiParameters(service.doCreateChatRequestParameters(ChatRequestParameters.builder().build(), customParameters));

        Object tools = parameters.customParameters().get("tools");
        assertNotNull(tools);
        assertEquals(2, ((List<?>) tools).size());
        assertFalse(parameters.customParameters().containsKey(ENABLE_WEB_SEARCH));
    }

    @Test
    void keepsMcpToolsAndDropsWebSearchWhenBothRequested() {
        ToolSpecification mcpTool = ToolSpecification.builder().name("echo").build();
        ChatRequestParameters defaultParameters = ChatRequestParameters.builder().toolSpecifications(List.of(mcpTool)).build();
        Map<String, Object> customParameters = new HashMap<>();
        customParameters.put(ENABLE_WEB_SEARCH, true);

        ChatRequestParameters parameters = service.doCreateChatRequestParameters(defaultParameters, customParameters);

        assertEquals(1, parameters.toolSpecifications().size());
        if (parameters instanceof OpenAiChatRequestParameters openAiParameters) {
            assertFalse(openAiParameters.customParameters().containsKey("tools"));
        }
        assertFalse(customParameters.containsKey(ENABLE_WEB_SEARCH));
    }

    @Test
    void injectsNothingWhenWebSearchDisabled() {
        Map<String, Object> customParameters = new HashMap<>();
        customParameters.put(ENABLE_WEB_SEARCH, false);

        ChatRequestParameters parameters = service.doCreateChatRequestParameters(ChatRequestParameters.builder().build(), customParameters);

        if (parameters instanceof OpenAiChatRequestParameters openAiParameters) {
            assertFalse(openAiParameters.customParameters().containsKey("tools"));
            assertFalse(openAiParameters.customParameters().containsKey(ENABLE_WEB_SEARCH));
        }
        assertFalse(customParameters.containsKey(ENABLE_WEB_SEARCH));
    }

    @Test
    void convertsThinkingAndWebSearchTogether() {
        Map<String, Object> customParameters = new HashMap<>();
        customParameters.put(ENABLE_THINKING, true);
        customParameters.put(ENABLE_WEB_SEARCH, true);

        OpenAiChatRequestParameters parameters = openAiParameters(service.doCreateChatRequestParameters(ChatRequestParameters.builder().build(), customParameters));

        assertEquals(Map.of("type", "enabled"), parameters.customParameters().get("thinking"));
        assertNotNull(parameters.customParameters().get("tools"));
        assertFalse(parameters.customParameters().containsKey(ENABLE_THINKING));
        assertFalse(parameters.customParameters().containsKey(ENABLE_WEB_SEARCH));
    }

    private OpenAiChatRequestParameters openAiParameters(ChatRequestParameters parameters) {
        assertTrue(parameters instanceof OpenAiChatRequestParameters, "expected OpenAiChatRequestParameters but got " + parameters.getClass().getName());
        return (OpenAiChatRequestParameters) parameters;
    }
}
