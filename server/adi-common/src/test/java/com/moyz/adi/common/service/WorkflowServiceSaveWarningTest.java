package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.dto.workflow.WfNodeDto;
import com.moyz.adi.common.dto.workflow.WfNodeWarning;
import com.moyz.adi.common.dto.workflow.WorkflowResp;
import com.moyz.adi.common.dto.workflow.WorkflowUpdateReq;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.Workflow;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.mapper.WorkflowMapper;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.MessageSource;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.context.support.StaticMessageSource;
import org.springframework.test.util.ReflectionTestUtils;
import tools.jackson.databind.node.ObjectNode;

import java.util.List;
import java.util.Locale;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * 保存工作流接口的接线：提醒挂在响应的 warnings 上，不阻止保存。
 * <p>
 * Wiring of the workflow save endpoint: the warnings ride on the response and never block the save.
 * </p>
 */
class WorkflowServiceSaveWarningTest {

    private static final long WORKFLOW_ID = 7L;

    private static final long HTTP_COMPONENT_ID = 39L;

    private WorkflowService service;

    private List<WfNodeDto> savedNodes = List.of();

    private GenericApplicationContext context;

    @BeforeEach
    void setup() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), Workflow.class);
        WorkflowMapper delegate = mock(WorkflowMapper.class);
        Workflow workflow = new Workflow();
        workflow.setId(WORKFLOW_ID);
        workflow.setUuid("wf-uuid");
        workflow.setTitle("workflow");
        workflow.setUserId(1L);
        when(delegate.selectOne(any())).thenReturn(workflow);
        when(delegate.selectList(any())).thenReturn(List.of(workflow));

        WorkflowNodeService nodeService = mock(WorkflowNodeService.class);
        WorkflowEdgeService edgeService = mock(WorkflowEdgeService.class);
        WorkflowComponentService componentService = mock(WorkflowComponentService.class);
        when(componentService.getAllEnable()).thenReturn(List.of(
                component(HTTP_COMPONENT_ID, "HttpRequest",
                        "{\"acl_deny_hosts\":[\"evil.example.com\"],\"acl_deny_ports\":[9999]}")));
        when(nodeService.listDtoByWfId(WORKFLOW_ID, true)).thenAnswer(invocation -> savedNodes);
        when(edgeService.listDtoByWfId(WORKFLOW_ID)).thenReturn(List.of());

        service = new WorkflowService();
        ReflectionTestUtils.setField(service, "baseMapper", MapperFixtures.proxy(WorkflowMapper.class, delegate));
        ReflectionTestUtils.setField(service, "entityClass", Workflow.class);
        ReflectionTestUtils.setField(service, "workflowNodeService", nodeService);
        ReflectionTestUtils.setField(service, "workflowEdgeService", edgeService);
        ReflectionTestUtils.setField(service, "workflowComponentService", componentService);
        ReflectionTestUtils.setField(service, "userService", mock(UserService.class));
        ThreadContext.setCurrentUser(admin());

        StaticMessageSource messages = new StaticMessageSource();
        messages.setUseCodeAsDefaultMessage(true);
        for (Locale locale : new Locale[]{Locale.ROOT, Locale.getDefault()}) {
            messages.addMessage("A_WF_EGRESS_DENIAL_HOST", locale, "host denied");
            messages.addMessage("A_WF_EGRESS_DENIAL_PORT", locale, "port {0}");
        }
        context = new GenericApplicationContext();
        context.registerBean("messageSource", MessageSource.class, () -> messages);
        context.refresh();
        new SpringUtil().setApplicationContext(context);
    }

    @AfterEach
    void cleanup() {
        context.close();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
        ThreadContext.unload();
    }

    @Test
    void savePointsOutHttpRequestNodesThatANameLevelRuleWillRefuse() {
        savedNodes = List.of(
                node("node-denied", "调用外部接口", HTTP_COMPONENT_ID, "http://evil.example.com/api"),
                node("node-port", "查询数据", HTTP_COMPONENT_ID, "http://api.example.com:9999/"),
                node("node-fine", "正常请求", HTTP_COMPONENT_ID, "https://api.example.com/"));

        WorkflowResp resp = service.update(request());

        assertEquals(List.of(
                warning("node-denied", "调用外部接口", "http://evil.example.com", "host denied"),
                warning("node-port", "查询数据", "http://api.example.com:9999", "port 9999")), resp.getWarnings());
    }

    @Test
    void saveWithoutRefusedNodesReportsNothing() {
        savedNodes = List.of(node("node-fine", "正常请求", HTTP_COMPONENT_ID, "https://api.example.com/"));

        assertTrue(service.update(request()).getWarnings().isEmpty());

        savedNodes = List.of();

        assertTrue(service.update(request()).getWarnings().isEmpty());
    }

    private static WorkflowUpdateReq request() {
        WorkflowUpdateReq req = new WorkflowUpdateReq();
        req.setUuid("wf-uuid");
        req.setNodes(List.of());
        req.setEdges(List.of());
        req.setDeleteNodes(List.of());
        req.setDeleteEdges(List.of());
        return req;
    }

    private static WfNodeDto node(String uuid, String title, long componentId, String url) {
        WfNodeDto node = new WfNodeDto();
        node.setUuid(uuid);
        node.setTitle(title);
        node.setWorkflowComponentId(componentId);
        node.setInputConfig(json("{}"));
        node.setNodeConfig(json("{\"url\":\"" + url + "\"}"));
        return node;
    }

    private static WorkflowComponent component(long id, String name, String config) {
        WorkflowComponent component = new WorkflowComponent();
        component.setId(id);
        component.setName(name);
        component.setComponentConfig(null == config ? null : json(config));
        return component;
    }

    private static WfNodeWarning warning(String nodeUuid, String nodeTitle, String target, String reason) {
        WfNodeWarning warning = new WfNodeWarning();
        warning.setNodeUuid(nodeUuid);
        warning.setNodeTitle(nodeTitle);
        warning.setTarget(target);
        warning.setReason(reason);
        return warning;
    }

    private static User admin() {
        User user = new User();
        user.setId(1L);
        user.setIsAdmin(true);
        return user;
    }

    private static ObjectNode json(String text) {
        return (ObjectNode) JsonUtil.toJsonNode(text);
    }
}
