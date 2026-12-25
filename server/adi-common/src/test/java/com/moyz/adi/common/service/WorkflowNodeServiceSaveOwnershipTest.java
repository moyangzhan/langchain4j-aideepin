package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.dto.workflow.WfNodeDto;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.mapper.WorkflowNodeMapper;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;
import tools.jackson.databind.node.ObjectNode;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Pins the row selection rule of {@code WorkflowNodeService.createOrUpdateNodes}:
 * the row to update comes from the stored row found by workflow id and uuid,
 * and a client-supplied id is ignored.
 */
class WorkflowNodeServiceSaveOwnershipTest {

    private static final long WORKFLOW_ID = 7L;

    private WorkflowNodeService service;

    private WorkflowNodeMapper nodeMapper;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), WorkflowNode.class);
        service = new WorkflowNodeService();
        nodeMapper = mock(WorkflowNodeMapper.class);
        WorkflowComponentService componentService = mock(WorkflowComponentService.class);
        when(componentService.getAllEnable()).thenReturn(List.of());
        ReflectionTestUtils.setField(service, "self", service);
        ReflectionTestUtils.setField(service, "baseMapper", nodeMapper);
        ReflectionTestUtils.setField(service, "workflowComponentService", componentService);

        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any())).thenAnswer(invocation -> invocation.getArgument(0));
        when(messageSource.getMessage(any(String.class), any(), any(), any())).thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
    }

    @AfterEach
    void tearDown() {
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void updateUsesTheStoredRowIdIgnoringTheClientId() {
        when(nodeMapper.selectOne(any())).thenReturn(storedNode(501L));
        WfNodeDto request = dto("node-uuid");
        request.setId(900L);

        service.createOrUpdateNodes(WORKFLOW_ID, List.of(request));

        ArgumentCaptor<WorkflowNode> captor = ArgumentCaptor.forClass(WorkflowNode.class);
        verify(nodeMapper).insertOrUpdate(captor.capture());
        assertEquals(501L, captor.getValue().getId());
    }

    @Test
    void newNodeIsInsertedWithoutAClientId() {
        when(nodeMapper.selectOne(any())).thenReturn(null);
        WfNodeDto request = dto("new-node");
        request.setId(900L);

        service.createOrUpdateNodes(WORKFLOW_ID, List.of(request));

        ArgumentCaptor<WorkflowNode> captor = ArgumentCaptor.forClass(WorkflowNode.class);
        verify(nodeMapper).insertOrUpdate(captor.capture());
        assertNull(captor.getValue().getId());
    }

    private static WorkflowNode storedNode(long id) {
        WorkflowNode node = new WorkflowNode();
        node.setId(id);
        node.setWorkflowId(WORKFLOW_ID);
        node.setUuid("node-uuid");
        return node;
    }

    private static WfNodeDto dto(String uuid) {
        WfNodeDto node = new WfNodeDto();
        node.setUuid(uuid);
        node.setWorkflowId(WORKFLOW_ID);
        node.setWorkflowComponentId(3L);
        node.setInputConfig((ObjectNode) JsonUtil.toJsonNode("{\"user_inputs\":[],\"ref_inputs\":[]}"));
        node.setNodeConfig((ObjectNode) JsonUtil.toJsonNode("{}"));
        return node;
    }
}
