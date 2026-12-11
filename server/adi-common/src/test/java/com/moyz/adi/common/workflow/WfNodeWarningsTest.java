package com.moyz.adi.common.workflow;

import com.moyz.adi.common.dto.workflow.WfNodeDto;
import com.moyz.adi.common.dto.workflow.WfNodeWarning;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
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

/**
 * 保存提醒：被拒绝的 HTTP 请求节点带目标和原因返回，节点标识随提醒返回；其他类型、未启用组件、
 * 不可用 URL 与检查出错都不产生提醒。
 * <p>
 * Save-time warnings: a refused HTTP request node comes back with its target, reason and node
 * identity; other node types, disabled components, unusable URLs and a failing check produce no
 * warning.
 * </p>
 */
class WfNodeWarningsTest {

    private static final long HTTP_COMPONENT_ID = 39L;

    private static final long ANSWER_COMPONENT_ID = 4L;

    private GenericApplicationContext context;

    @BeforeEach
    void setup() {
        StaticMessageSource messages = new StaticMessageSource();
        messages.setUseCodeAsDefaultMessage(true);
        for (Locale locale : new Locale[]{Locale.ROOT, Locale.getDefault()}) {
            messages.addMessage("A_WF_HTTP_DENIAL_HOST", locale, "host denied");
            messages.addMessage("A_WF_HTTP_DENIAL_PORT", locale, "port {0}");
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
    }

    @Test
    void httpRequestNodesAreCheckedAndCarryTheirIdentity() {
        List<WfNodeWarning> warnings = WfNodeWarnings.checkAll(List.of(
                        node("node-denied", "调用外部接口", HTTP_COMPONENT_ID, "http://evil.example.com/api"),
                        node("node-fine", "正常请求", HTTP_COMPONENT_ID, "https://api.example.com/")),
                List.of(component(HTTP_COMPONENT_ID, "HttpRequest", "{\"acl_deny_hosts\":[\"evil.example.com\"]}")));

        assertEquals(List.of(warning("node-denied", "调用外部接口", "http://evil.example.com", "host denied")), warnings);
    }

    @Test
    void otherComponentsAndUnknownComponentsYieldNoWarning() {
        List<WorkflowComponent> components = List.of(component(ANSWER_COMPONENT_ID, "Answer", null));

        assertTrue(WfNodeWarnings.checkAll(
                List.of(node("node-answer", "回答", ANSWER_COMPONENT_ID, "http://evil.example.com/")), components).isEmpty());
        assertTrue(WfNodeWarnings.checkAll(
                List.of(node("node-retired", "已停用的组件", 999L, "http://evil.example.com/")), components).isEmpty());
        assertTrue(WfNodeWarnings.checkAll(List.of(), components).isEmpty());
        assertTrue(WfNodeWarnings.checkAll(null, components).isEmpty());
    }

    @Test
    void nodesWithoutAUsableUrlYieldNoWarning() {
        List<WorkflowComponent> components =
                List.of(component(HTTP_COMPONENT_ID, "HttpRequest", "{\"acl_deny_hosts\":[\"evil.example.com\"]}"));

        assertTrue(WfNodeWarnings.checkAll(List.of(
                node("node-empty", "还没填地址", HTTP_COMPONENT_ID, ""),
                node("node-relative", "相对路径", HTTP_COMPONENT_ID, "/relative/path"),
                node("node-bad-url", "地址还没填完", HTTP_COMPONENT_ID, "http://a b/")), components).isEmpty());
    }

    @Test
    void aCheckThatFailsIsSkippedInsteadOfBlockingTheSave() {
        WfNodeDto broken = node("node-broken", "配置还没生成", HTTP_COMPONENT_ID, "http://evil.example.com/");
        broken.setNodeConfig(null);
        WfNodeDto refused = node("node-denied", "调用外部接口", HTTP_COMPONENT_ID, "http://evil.example.com/api");

        List<WfNodeWarning> warnings = WfNodeWarnings.checkAll(List.of(broken, refused),
                List.of(component(HTTP_COMPONENT_ID, "HttpRequest", "{\"acl_deny_hosts\":[\"evil.example.com\"]}")));

        assertEquals(List.of(warning("node-denied", "调用外部接口", "http://evil.example.com", "host denied")), warnings);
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

    private static ObjectNode json(String text) {
        return (ObjectNode) JsonUtil.toJsonNode(text);
    }
}
