package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.AbstractWrapper;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.dto.workflow.WfEdgeReq;
import com.moyz.adi.common.entity.WorkflowEdge;
import com.moyz.adi.common.mapper.WorkflowEdgeMapper;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Pins the row selection rule of {@code WorkflowEdgeService.createOrUpdateEdges}:
 * the stored row is looked up by workflow id and uuid, and a client-supplied id is ignored.
 */
class WorkflowEdgeServiceSaveOwnershipTest {

    private static final long WORKFLOW_ID = 7L;

    private WorkflowEdgeService service;

    private WorkflowEdgeMapper edgeMapper;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), WorkflowEdge.class);
        service = new WorkflowEdgeService();
        edgeMapper = mock(WorkflowEdgeMapper.class);
        ReflectionTestUtils.setField(service, "self", service);
        ReflectionTestUtils.setField(service, "baseMapper", edgeMapper);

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
        when(edgeMapper.selectOne(any())).thenReturn(storedEdge(601L));
        WfEdgeReq request = dto("edge-uuid");
        request.setId(900L);

        service.createOrUpdateEdges(WORKFLOW_ID, List.of(request));

        ArgumentCaptor<WorkflowEdge> captor = ArgumentCaptor.forClass(WorkflowEdge.class);
        verify(edgeMapper).insertOrUpdate(captor.capture());
        assertEquals(601L, captor.getValue().getId());
    }

    @Test
    void newEdgeIsInsertedWithoutAClientId() {
        when(edgeMapper.selectOne(any())).thenReturn(null);
        WfEdgeReq request = dto("new-edge");
        request.setId(900L);

        service.createOrUpdateEdges(WORKFLOW_ID, List.of(request));

        ArgumentCaptor<WorkflowEdge> captor = ArgumentCaptor.forClass(WorkflowEdge.class);
        verify(edgeMapper).insertOrUpdate(captor.capture());
        assertNull(captor.getValue().getId());
    }

    @Test
    void lookupIsScopedToTheTargetWorkflow() {
        when(edgeMapper.selectOne(any())).thenReturn(storedEdge(601L));

        service.createOrUpdateEdges(WORKFLOW_ID, List.of(dto("edge-uuid")));

        ArgumentCaptor<Wrapper<WorkflowEdge>> captor = castWrapperCaptor();
        verify(edgeMapper).selectOne(captor.capture());
        AbstractWrapper<WorkflowEdge, ?, ?> wrapper = (AbstractWrapper<WorkflowEdge, ?, ?>) captor.getValue();
        String segment = wrapper.getSqlSegment().toLowerCase();
        assertTrue(segment.contains("workflow_id"), "the workflow_id filter is missing");
        assertTrue(segment.contains("uuid"), "the uuid filter is missing");
        assertTrue(segment.contains("is_deleted"), "the is_deleted filter is missing");
        assertTrue(wrapper.getParamNameValuePairs().containsValue(WORKFLOW_ID), "the workflow id value is missing");
        assertTrue(wrapper.getParamNameValuePairs().containsValue("edge-uuid"), "the uuid value is missing");
    }

    @SuppressWarnings("unchecked")
    private static ArgumentCaptor<Wrapper<WorkflowEdge>> castWrapperCaptor() {
        return ArgumentCaptor.forClass((Class<Wrapper<WorkflowEdge>>) (Class<?>) Wrapper.class);
    }

    private static WorkflowEdge storedEdge(long id) {
        WorkflowEdge edge = new WorkflowEdge();
        edge.setId(id);
        edge.setWorkflowId(WORKFLOW_ID);
        edge.setUuid("edge-uuid");
        return edge;
    }

    private static WfEdgeReq dto(String uuid) {
        WfEdgeReq edge = new WfEdgeReq();
        edge.setUuid(uuid);
        edge.setWorkflowId(WORKFLOW_ID);
        edge.setSourceNodeUuid("source-node");
        edge.setTargetNodeUuid("target-node");
        return edge;
    }
}
