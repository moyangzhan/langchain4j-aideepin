package com.moyz.adi.common.workflow.node.google;

import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.interfaces.AbstractSearchEngineService;
import com.moyz.adi.common.searchengine.SearchEngineServiceContext;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import com.moyz.adi.common.workflow.WfNodeState;
import com.moyz.adi.common.workflow.WfState;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.MessageSource;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.context.support.StaticMessageSource;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;
import java.util.Locale;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * A Google search node refuses to run when Google search is not configured,
 * returning the dedicated unavailable error instead of an empty result.
 */
class GoogleNodeTest {

    private GenericApplicationContext context;

    @BeforeEach
    void setup() {
        StaticMessageSource messages = new StaticMessageSource();
        messages.setUseCodeAsDefaultMessage(true);
        for (Locale locale : new Locale[]{Locale.ROOT, Locale.getDefault()}) {
            messages.addMessage("A_SEARCH_UNAVAILABLE", locale, "search unavailable");
        }
        context = new GenericApplicationContext();
        context.registerBean("messageSource", MessageSource.class, () -> messages);
        context.refresh();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", context);
    }

    @AfterEach
    void cleanup() {
        context.close();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
        SearchEngineServiceContext.NAME_TO_SEARCHER.remove(AdiConstant.SearchEngineName.GOOGLE);
    }

    @Test
    void runFailsWithSearchUnavailableWhenGoogleSearchIsNotConfigured() {
        AbstractSearchEngineService<?> google = mock(AbstractSearchEngineService.class);
        when(google.isEnabled()).thenReturn(false);
        SearchEngineServiceContext.NAME_TO_SEARCHER.put(AdiConstant.SearchEngineName.GOOGLE, google);
        GoogleNode node = node();

        BaseException exception = assertThrows(BaseException.class, node::onProcess);

        assertEquals(ErrorEnum.A_SEARCH_UNAVAILABLE.getCode(), exception.getCode());
    }

    private GoogleNode node() {
        WorkflowComponent component = new WorkflowComponent();
        component.setId(13L);
        component.setName("Google");
        WorkflowNode node = new WorkflowNode();
        node.setId(1L);
        node.setUuid("google-node");
        node.setTitle("Google搜索");
        node.setWorkflowComponentId(13L);
        node.setNodeConfig((tools.jackson.databind.node.ObjectNode)
                JsonUtil.toJsonNode("{\"query\":\"weather\",\"top_n\":3}"));
        return new GoogleNode(component, node, new WfState(new User(), List.of(), "run"), new WfNodeState());
    }
}
