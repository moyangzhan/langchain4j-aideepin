package com.moyz.adi.common.workflow.node.knowledgeretrieval;

import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.service.KbDocumentService;
import com.moyz.adi.common.service.KnowledgeBaseService;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import com.moyz.adi.common.workflow.NodeProcessResult;
import com.moyz.adi.common.workflow.WfNodeInputConfig;
import com.moyz.adi.common.workflow.WfNodeState;
import com.moyz.adi.common.workflow.WfState;
import com.moyz.adi.common.workflow.data.NodeIOData;
import com.moyz.adi.common.workflow.node.AbstractWfNode;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.context.support.StaticMessageSource;
import org.springframework.test.util.ReflectionTestUtils;
import tools.jackson.databind.node.ObjectNode;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * The knowledge retrieval node checks read access for the workflow's user before retrieving;
 * on denial it fails as not found without building a retriever.
 */
class KnowledgeRetrievalNodeAccessTest {

    private static final String KB_UUID = "kb-uuid";

    private KnowledgeBaseService knowledgeBaseService;

    private KbDocumentService kbDocumentService;

    private WfState wfState;

    private User user;

    @BeforeEach
    void setUp() {
        knowledgeBaseService = mock(KnowledgeBaseService.class);
        kbDocumentService = mock(KbDocumentService.class);
        when(kbDocumentService.listDisabledItemUuids(KB_UUID)).thenReturn(List.of());

        StaticMessageSource messages = new StaticMessageSource();
        messages.setUseCodeAsDefaultMessage(true);
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        when(applicationContext.getBean(KnowledgeBaseService.class)).thenReturn(knowledgeBaseService);
        when(applicationContext.getBean(KbDocumentService.class)).thenReturn(kbDocumentService);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messages);
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);

        user = user(7L, false);
        wfState = new WfState(user, List.of(NodeIOData.createByText("input", "input", "question")), "wf-runtime-uuid");
    }

    @AfterEach
    void tearDown() {
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void deniedReadStopsTheNodeBeforeRetrieval() {
        doThrow(new BaseException(ErrorEnum.A_DATA_NOT_FOUND))
                .when(knowledgeBaseService).checkReadPrivilege(user, KB_UUID);

        RuntimeException failure = assertThrows(RuntimeException.class, () -> process());

        BaseException denial = (BaseException) failure.getCause();
        assertEquals(ErrorEnum.A_DATA_NOT_FOUND.getCode(), denial.getCode());
        verify(knowledgeBaseService).checkReadPrivilege(user, KB_UUID);
        verifyNoInteractions(kbDocumentService);
    }

    @Test
    void emptyInputReturnsWithoutCheckingReadAccess() {
        wfState = new WfState(user, List.of(NodeIOData.createByText("input", "input", "")), "wf-runtime-uuid");
        doThrow(new BaseException(ErrorEnum.A_DATA_NOT_FOUND))
                .when(knowledgeBaseService).checkReadPrivilege(user, KB_UUID);

        node().process(null, null);

        verifyNoInteractions(knowledgeBaseService);
        verifyNoInteractions(kbDocumentService);
    }

    @Test
    void noInputAtAllReturnsAnEmptyResultWithoutCheckingReadAccess() {
        wfState = new WfState(user, List.of(), "wf-runtime-uuid");
        doThrow(new BaseException(ErrorEnum.A_DATA_NOT_FOUND))
                .when(knowledgeBaseService).checkReadPrivilege(user, KB_UUID);

        NodeProcessResult result = node().process(null, null);

        assertEquals("", result.getContent().get(0).valueToString());
        verifyNoInteractions(knowledgeBaseService);
        verifyNoInteractions(kbDocumentService);
    }

    private void process() {
        node().process(null, null);
    }

    private AbstractWfNode node() {
        WorkflowComponent component = new WorkflowComponent();
        component.setId(29L);
        component.setName("KnowledgeRetrieval");

        WorkflowNode node = new WorkflowNode();
        node.setUuid("node-uuid");
        node.setTitle("知识检索");
        node.setWorkflowComponentId(29L);
        node.setInputConfig(new WfNodeInputConfig());
        node.setNodeConfig((ObjectNode) JsonUtil.toJsonNode(
                "{\"knowledge_base_uuid\":\"" + KB_UUID + "\",\"score\":0.6,\"top_n\":3,\"is_strict\":false}"));

        return new KnowledgeRetrievalNode(component, node, wfState, new WfNodeState());
    }

    private static User user(Long id, Boolean isAdmin) {
        User user = new User();
        user.setId(id);
        user.setIsAdmin(isAdmin);
        return user;
    }
}
