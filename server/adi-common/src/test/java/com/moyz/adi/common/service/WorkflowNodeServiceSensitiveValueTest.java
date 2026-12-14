package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.dto.workflow.WfNodeDto;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.mapper.WorkflowNodeMapper;
import com.moyz.adi.common.util.AesUtil;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.workflow.WfNodeInputConfig;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.util.List;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.atLeast;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 不带敏感信息时节点配置的去向：邮件节点的密码和 HTTP 请求节点的请求头的值被清空，其余内容原样保留。
 * <p>
 * What happens to node config without sensitive values: the mail node's password and the values of the
 * HTTP request node's headers are cleared, everything else is kept as it is.
 * </p>
 */
class WorkflowNodeServiceSensitiveValueTest {

    private static final long WORKFLOW_ID = 7L;

    private static final long TARGET_WORKFLOW_ID = 8L;

    private static final long MAIL_COMPONENT_ID = 37L;

    private static final long HTTP_COMPONENT_ID = 39L;

    private static final long LLM_COMPONENT_ID = 3L;

    private WorkflowNodeService service;

    private WorkflowNodeMapper nodeMapper;

    private WorkflowComponentService componentService;

    private String originalKey;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), WorkflowNode.class);
        service = new WorkflowNodeService();
        nodeMapper = mock(WorkflowNodeMapper.class);
        componentService = mock(WorkflowComponentService.class);
        when(componentService.getAllEnable()).thenReturn(List.of(
                component(MAIL_COMPONENT_ID, "MailSend"),
                component(HTTP_COMPONENT_ID, "HttpRequest"),
                component(LLM_COMPONENT_ID, "Answer")));
        ReflectionTestUtils.setField(service, "self", service);
        ReflectionTestUtils.setField(service, "baseMapper", nodeMapper);
        ReflectionTestUtils.setField(service, "workflowComponentService", componentService);
        originalKey = AesUtil.AES_KEY;
        AesUtil.AES_KEY = "0123456789abcdef";
    }

    @AfterEach
    void tearDown() {
        AesUtil.AES_KEY = originalKey;
    }

    @Test
    void listingWithoutSensitiveValuesClearsOnlyThoseValues() {
        String cipher = AesUtil.encrypt("secret");
        WorkflowNode mail = node("mail", MAIL_COMPONENT_ID, mailConfig(cipher));
        WorkflowNode http = node("http", HTTP_COMPONENT_ID,
                "{\"url\":\"https://api.example.com\",\"headers\":[{\"name\":\"Authorization\",\"value\":\"Bearer token\"},"
                        + "{\"name\":\"Content-Type\",\"value\":\"application/json\"}],\"json_body\":{\"q\":\"{var}\"}}");
        WorkflowNode answer = node("answer", LLM_COMPONENT_ID, "{\"prompt\":\"Summarize {var}\"}");
        ObjectNode storedMailConfig = mail.getNodeConfig();
        when(nodeMapper.selectList(any())).thenReturn(List.of(mail, http, answer));

        List<WfNodeDto> nodes = service.listDtoByWfId(WORKFLOW_ID, false);

        ObjectNode mailConfig = nodes.get(0).getNodeConfig();
        assertFalse(mailConfig.get("sender").has("password"));
        assertEquals("mailer@example.com", mailConfig.get("sender").get("mail").asText());
        assertEquals("to@example.com", mailConfig.get("to_mails").asText());
        assertEquals("smtp.example.com", mailConfig.get("smtp").get("host").asText());

        ObjectNode httpConfig = nodes.get(1).getNodeConfig();
        ArrayNode headers = (ArrayNode) httpConfig.get("headers");
        assertEquals("Authorization", headers.get(0).get("name").asText());
        assertEquals("", headers.get(0).get("value").asText());
        assertEquals("Content-Type", headers.get(1).get("name").asText());
        assertEquals("", headers.get(1).get("value").asText());
        assertEquals("https://api.example.com", httpConfig.get("url").asText());
        assertEquals("{\"q\":\"{var}\"}", httpConfig.get("json_body").toString());

        assertEquals(answer.getNodeConfig(), nodes.get(2).getNodeConfig());
        assertEquals(cipher, storedMailConfig.get("sender").get("password").asText());
    }

    @Test
    void listingWithSensitiveValuesDecryptsTheMailPassword() {
        when(nodeMapper.selectList(any())).thenReturn(List.of(node("mail", MAIL_COMPONENT_ID, mailConfig(AesUtil.encrypt("secret")))));

        List<WfNodeDto> nodes = service.listDtoByWfId(WORKFLOW_ID);

        assertEquals("secret", nodes.get(0).getNodeConfig().get("sender").get("password").asText());
    }

    @Test
    void copyingWithoutSensitiveValuesStoresNone() {
        WorkflowNode mail = node("mail", MAIL_COMPONENT_ID, mailConfig(AesUtil.encrypt("secret")));
        WorkflowNode http = node("http", HTTP_COMPONENT_ID,
                "{\"headers\":[{\"name\":\"Authorization\",\"value\":\"Bearer token\"}]}");
        when(nodeMapper.selectList(any())).thenReturn(List.of(mail, http));

        WorkflowNodeService.CopyResult result = service.copyByWorkflowId(WORKFLOW_ID, TARGET_WORKFLOW_ID, false);

        List<WorkflowNode> copies = insertedNodes();
        assertFalse(copies.get(0).getNodeConfig().get("sender").has("password"));
        assertEquals("Authorization", copies.get(1).getNodeConfig().get("headers").get(0).get("name").asText());
        assertEquals("", copies.get(1).getNodeConfig().get("headers").get(0).get("value").asText());
        assertEquals("Bearer token", http.getNodeConfig().get("headers").get(0).get("value").asText());
        assertTrue(mail.getNodeConfig().get("sender").has("password"));
        assertEquals(Set.of("mail", "http"), result.clearedSensitiveValues().keySet());
    }

    @Test
    void copyingWithSensitiveValuesStoresTheNodesAsStored() {
        String cipher = AesUtil.encrypt("secret");
        when(nodeMapper.selectList(any())).thenReturn(List.of(node("mail", MAIL_COMPONENT_ID, mailConfig(cipher))));

        WorkflowNodeService.CopyResult result = service.copyByWorkflowId(WORKFLOW_ID, TARGET_WORKFLOW_ID, true);

        assertEquals(cipher, insertedNodes().get(0).getNodeConfig().get("sender").get("password").asText());
        assertTrue(result.clearedSensitiveValues().isEmpty());
    }

    @Test
    void aNodeWithoutSensitiveValuesIsNotReportedAsCleared() {
        when(nodeMapper.selectList(any())).thenReturn(List.of(
                node("mail", MAIL_COMPONENT_ID, mailConfig("")),
                node("answer", LLM_COMPONENT_ID, "{\"prompt\":\"Summarize {var}\"}")));

        WorkflowNodeService.CopyResult result = service.copyByWorkflowId(WORKFLOW_ID, TARGET_WORKFLOW_ID, false);

        assertTrue(result.clearedSensitiveValues().isEmpty());
    }

    @Test
    void nodesOfADisabledComponentAreClearedToo() {
        when(componentService.getAllEnable()).thenReturn(List.of(component(LLM_COMPONENT_ID, "Answer")));
        when(componentService.getById(HTTP_COMPONENT_ID)).thenReturn(component(HTTP_COMPONENT_ID, "HttpRequest"));
        when(nodeMapper.selectList(any())).thenReturn(List.of(node("http", HTTP_COMPONENT_ID,
                "{\"headers\":[{\"name\":\"X-Api-Key\",\"value\":\"secret-key\"}]}")));

        List<WfNodeDto> nodes = service.listDtoByWfId(WORKFLOW_ID, false);

        assertEquals("", nodes.get(0).getNodeConfig().get("headers").get(0).get("value").asText());
    }

    @Test
    void nodeOfAMissingComponentGetsAnEmptyConfig() {
        when(componentService.getAllEnable()).thenReturn(List.of());
        when(componentService.getById(99L)).thenReturn(null);
        when(nodeMapper.selectList(any())).thenReturn(List.of(node("orphan", 99L, "{\"anything\":\"secret\"}")));

        List<WfNodeDto> nodes = service.listDtoByWfId(WORKFLOW_ID, false);

        assertTrue(nodes.get(0).getNodeConfig().isEmpty());
    }

    private List<WorkflowNode> insertedNodes() {
        ArgumentCaptor<WorkflowNode> captor = ArgumentCaptor.forClass(WorkflowNode.class);
        verify(nodeMapper, atLeast(0)).insert(captor.capture());
        return captor.getAllValues();
    }

    private static String mailConfig(String password) {
        return "{\"sender_type\":2,\"to_mails\":\"to@example.com\",\"subject\":\"subject\",\"content\":\"content\","
                + "\"sender\":{\"name\":\"mailer\",\"password\":\"" + password + "\",\"mail\":\"mailer@example.com\"},"
                + "\"smtp\":{\"host\":\"smtp.example.com\",\"port\":25}}";
    }

    private static WorkflowNode node(String uuid, long componentId, String nodeConfig) {
        WorkflowNode node = new WorkflowNode();
        node.setWorkflowId(WORKFLOW_ID);
        node.setUuid(uuid);
        node.setWorkflowComponentId(componentId);
        node.setInputConfig(new WfNodeInputConfig());
        node.setNodeConfig((ObjectNode) JsonUtil.toJsonNode(nodeConfig));
        return node;
    }

    private static WorkflowComponent component(long id, String name) {
        WorkflowComponent component = new WorkflowComponent();
        component.setId(id);
        component.setName(name);
        return component;
    }
}
