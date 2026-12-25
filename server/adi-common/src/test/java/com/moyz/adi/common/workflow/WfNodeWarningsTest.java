package com.moyz.adi.common.workflow;

import com.moyz.adi.common.dto.workflow.WfNodeDto;
import com.moyz.adi.common.dto.workflow.WfNodeWarning;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.interfaces.AbstractSearchEngineService;
import com.moyz.adi.common.searchengine.SearchEngineServiceContext;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.service.KnowledgeBaseService;
import com.moyz.adi.common.cosntant.AdiConstant;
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
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Save-time warnings: a refused HTTP request node, or a knowledge base the saver cannot read,
 * comes back with its target, reason and node identity;
 * other node types, disabled components, unusable URLs and a failing check produce no warning.
 */
class WfNodeWarningsTest {

    private static final long HTTP_COMPONENT_ID = 39L;

    private static final long ANSWER_COMPONENT_ID = 4L;

    private static final long GOOGLE_COMPONENT_ID = 13L;

    private GenericApplicationContext context;

    private KnowledgeBaseService knowledgeBaseService;

    private final User user = user();

    @BeforeEach
    void setup() {
        StaticMessageSource messages = new StaticMessageSource();
        messages.setUseCodeAsDefaultMessage(true);
        for (Locale locale : new Locale[]{Locale.ROOT, Locale.getDefault()}) {
            messages.addMessage("A_WF_EGRESS_DENIAL_HOST", locale, "host denied");
            messages.addMessage("A_WF_EGRESS_DENIAL_PORT", locale, "port {0}");
            messages.addMessage("A_WF_KB_NOT_READABLE", locale, "not readable");
            messages.addMessage("A_SEARCH_UNAVAILABLE", locale, "search unavailable");
        }
        context = new GenericApplicationContext();
        knowledgeBaseService = mock(KnowledgeBaseService.class);
        context.registerBean("messageSource", MessageSource.class, () -> messages);
        context.registerBean(KnowledgeBaseService.class, () -> knowledgeBaseService);
        context.refresh();
        new SpringUtil().setApplicationContext(context);
    }

    @AfterEach
    void cleanup() {
        context.close();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
        SearchEngineServiceContext.NAME_TO_SEARCHER.remove(AdiConstant.SearchEngineName.GOOGLE);
    }

    @Test
    void httpRequestNodesAreCheckedAndCarryTheirIdentity() {
        List<WfNodeWarning> warnings = WfNodeWarnings.checkAllOnSave(List.of(
                        node("node-denied", "调用外部接口", HTTP_COMPONENT_ID, "http://evil.example.com/api"),
                        node("node-fine", "正常请求", HTTP_COMPONENT_ID, "https://api.example.com/")),
                List.of(component(HTTP_COMPONENT_ID, "HttpRequest", "{\"acl_deny_hosts\":[\"evil.example.com\"]}")), user);

        assertEquals(List.of(warning("node-denied", "调用外部接口", "http://evil.example.com", "host denied")), warnings);
    }

    @Test
    void otherComponentsAndUnknownComponentsYieldNoWarning() {
        List<WorkflowComponent> components = List.of(component(ANSWER_COMPONENT_ID, "Answer", null));

        assertTrue(WfNodeWarnings.checkAllOnSave(
                List.of(node("node-answer", "回答", ANSWER_COMPONENT_ID, "http://evil.example.com/")), components, user).isEmpty());
        assertTrue(WfNodeWarnings.checkAllOnSave(
                List.of(node("node-retired", "已停用的组件", 999L, "http://evil.example.com/")), components, user).isEmpty());
        assertTrue(WfNodeWarnings.checkAllOnSave(List.of(), components, user).isEmpty());
        assertTrue(WfNodeWarnings.checkAllOnSave(null, components, user).isEmpty());
    }

    @Test
    void checksThatNeedNoIdentityStillRunWithoutAUser() {
        List<WorkflowComponent> components =
                List.of(component(HTTP_COMPONENT_ID, "HttpRequest", "{\"acl_deny_hosts\":[\"evil.example.com\"]}"));

        List<WfNodeWarning> warnings = WfNodeWarnings.checkAllOnSave(
                List.of(node("node-denied", "调用外部接口", HTTP_COMPONENT_ID, "http://evil.example.com/api")),
                components, null);

        assertEquals(List.of(warning("node-denied", "调用外部接口", "http://evil.example.com", "host denied")), warnings);
    }

    @Test
    void aKnowledgeBaseCheckIsSkippedWithoutAUser() {
        long kbComponentId = 29L;
        WfNodeDto node = knowledgeNode("node-kb", "知识检索", kbComponentId, "private-kb", "alice's kb");

        assertTrue(WfNodeWarnings.checkAllOnSave(
                List.of(node), List.of(component(kbComponentId, "KnowledgeRetrieval", null)), null).isEmpty());
        verifyNoInteractions(knowledgeBaseService);
    }

    @Test
    void nodesWithoutAUsableUrlYieldNoWarning() {
        List<WorkflowComponent> components =
                List.of(component(HTTP_COMPONENT_ID, "HttpRequest", "{\"acl_deny_hosts\":[\"evil.example.com\"]}"));

        assertTrue(WfNodeWarnings.checkAllOnSave(List.of(
                node("node-empty", "还没填地址", HTTP_COMPONENT_ID, ""),
                node("node-relative", "相对路径", HTTP_COMPONENT_ID, "/relative/path"),
                node("node-bad-url", "地址还没填完", HTTP_COMPONENT_ID, "http://a b/")), components, user).isEmpty());
    }

    @Test
    void aCheckThatFailsIsSkippedInsteadOfBlockingTheSave() {
        WfNodeDto broken = node("node-broken", "配置还没生成", HTTP_COMPONENT_ID, "http://evil.example.com/");
        broken.setNodeConfig(null);
        WfNodeDto refused = node("node-denied", "调用外部接口", HTTP_COMPONENT_ID, "http://evil.example.com/api");

        List<WfNodeWarning> warnings = WfNodeWarnings.checkAllOnSave(List.of(broken, refused),
                List.of(component(HTTP_COMPONENT_ID, "HttpRequest", "{\"acl_deny_hosts\":[\"evil.example.com\"]}")), user);

        assertEquals(List.of(warning("node-denied", "调用外部接口", "http://evil.example.com", "host denied")), warnings);
    }

    @Test
    void aKnowledgeBaseTheSaverCannotReadIsWarnedAbout() {
        long kbComponentId = 29L;
        WfNodeDto node = knowledgeNode("node-kb", "知识检索", kbComponentId, "private-kb", "alice's kb");
        doThrow(new BaseException(ErrorEnum.A_DATA_NOT_FOUND))
                .when(knowledgeBaseService).checkReadPrivilege(user, "private-kb");

        List<WfNodeWarning> warnings = WfNodeWarnings.checkAllOnSave(
                List.of(node), List.of(component(kbComponentId, "KnowledgeRetrieval", null)), user);

        assertEquals(List.of(warning("node-kb", "知识检索", "alice's kb", "not readable")), warnings);
    }

    @Test
    void ableToReadKnowledgeBaseYieldsNoWarning() {
        long kbComponentId = 29L;
        WfNodeDto node = knowledgeNode("node-kb", "知识检索", kbComponentId, "shared-kb", "shared kb");

        assertTrue(WfNodeWarnings.checkAllOnSave(
                List.of(node), List.of(component(kbComponentId, "KnowledgeRetrieval", null)), user).isEmpty());
    }

    @Test
    void googleNodesWarnWhenSearchIsNotConfigured() {
        long googleComponentId = GOOGLE_COMPONENT_ID;
        WfNodeDto node = new WfNodeDto();
        node.setUuid("node-google");
        node.setTitle("Google搜索");
        node.setWorkflowComponentId(googleComponentId);
        node.setNodeConfig(json("{}"));
        AbstractSearchEngineService<?> google = mock(AbstractSearchEngineService.class);
        when(google.isEnabled()).thenReturn(false);
        SearchEngineServiceContext.NAME_TO_SEARCHER.put(AdiConstant.SearchEngineName.GOOGLE, google);

        List<WfNodeWarning> warnings = WfNodeWarnings.checkAllOnSave(
                List.of(node), List.of(component(googleComponentId, "Google", null)), user);

        assertEquals(List.of(warning("node-google", "Google搜索", "Google", "search unavailable")), warnings);
    }

    @Test
    void googleNodesYieldNoWarningWhenSearchIsConfigured() {
        long googleComponentId = GOOGLE_COMPONENT_ID;
        WfNodeDto node = new WfNodeDto();
        node.setUuid("node-google");
        node.setTitle("Google搜索");
        node.setWorkflowComponentId(googleComponentId);
        node.setNodeConfig(json("{}"));
        AbstractSearchEngineService<?> google = mock(AbstractSearchEngineService.class);
        when(google.isEnabled()).thenReturn(true);
        SearchEngineServiceContext.NAME_TO_SEARCHER.put(AdiConstant.SearchEngineName.GOOGLE, google);

        assertTrue(WfNodeWarnings.checkAllOnSave(
                List.of(node), List.of(component(googleComponentId, "Google", null)), user).isEmpty());
    }

    private static WfNodeDto knowledgeNode(String uuid, String title, long componentId, String kbUuid, String kbName) {
        WfNodeDto node = new WfNodeDto();
        node.setUuid(uuid);
        node.setTitle(title);
        node.setWorkflowComponentId(componentId);
        node.setInputConfig(json("{}"));
        node.setNodeConfig(json("{\"knowledge_base_uuid\":\"" + kbUuid
                + "\",\"knowledge_base_name\":\"" + kbName + "\"}"));
        return node;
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

    private static User user() {
        User user = new User();
        user.setId(7L);
        user.setIsAdmin(false);
        return user;
    }
}
