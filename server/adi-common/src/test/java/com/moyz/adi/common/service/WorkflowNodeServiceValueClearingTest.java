package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.dto.workflow.WfNodeDto;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.WorkflowNodeMapper;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.util.AesUtil;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import com.moyz.adi.common.workflow.WfComponentNameEnum;
import com.moyz.adi.common.workflow.WfNodeInputConfig;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.context.support.StaticMessageSource;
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
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * What a stripped listing and a copy do to a node config: the mail node's password is cleared,
 * the HTTP request node's header values are cleared except a whitelist of non-sensitive headers,
 * a copy also drops a knowledge base the copier cannot read, and everything else is kept as it is.
 */
class WorkflowNodeServiceValueClearingTest {

    private static final long WORKFLOW_ID = 7L;

    private static final long TARGET_WORKFLOW_ID = 8L;

    private static final long MAIL_COMPONENT_ID = 37L;

    private static final long HTTP_COMPONENT_ID = 39L;

    private static final long LLM_COMPONENT_ID = 3L;

    private static final long KNOWLEDGE_COMPONENT_ID = 29L;

    private WorkflowNodeService service;

    private WorkflowNodeMapper nodeMapper;

    private WorkflowComponentService componentService;

    private KnowledgeBaseService knowledgeBaseService;

    private final User copier = user(7L);

    private String originalKey;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), WorkflowNode.class);
        service = new WorkflowNodeService();
        nodeMapper = mock(WorkflowNodeMapper.class);
        componentService = mock(WorkflowComponentService.class);
        knowledgeBaseService = mock(KnowledgeBaseService.class);
        when(componentService.getAllEnable()).thenReturn(List.of(
                component(MAIL_COMPONENT_ID, "MailSend"),
                component(HTTP_COMPONENT_ID, "HttpRequest"),
                component(LLM_COMPONENT_ID, "Answer"),
                component(KNOWLEDGE_COMPONENT_ID, "KnowledgeRetrieval")));
        ReflectionTestUtils.setField(service, "self", service);
        ReflectionTestUtils.setField(service, "baseMapper", nodeMapper);
        ReflectionTestUtils.setField(service, "workflowComponentService", componentService);
        ReflectionTestUtils.setField(service, "knowledgeBaseService", knowledgeBaseService);
        ThreadContext.setCurrentUser(copier);

        StaticMessageSource messages = new StaticMessageSource();
        messages.setUseCodeAsDefaultMessage(true);
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messages);
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
        originalKey = AesUtil.AES_KEY;
        AesUtil.AES_KEY = "0123456789abcdef";
    }

    @AfterEach
    void tearDown() {
        AesUtil.AES_KEY = originalKey;
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
        ThreadContext.unload();
    }

    @Test
    void listingWithoutInaccessibleValuesClearsOnlyTheSensitiveOnes() {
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
        assertEquals("application/json", headers.get(1).get("value").asText());
        assertEquals("https://api.example.com", httpConfig.get("url").asText());
        assertEquals("{\"q\":\"{var}\"}", httpConfig.get("json_body").toString());

        assertEquals(answer.getNodeConfig(), nodes.get(2).getNodeConfig());
        assertEquals(cipher, storedMailConfig.get("sender").get("password").asText());
    }

    @Test
    void listingWithInaccessibleValuesDecryptsTheMailPassword() {
        when(nodeMapper.selectList(any())).thenReturn(List.of(node("mail", MAIL_COMPONENT_ID, mailConfig(CredentialCipher.encryptIfNeeded("secret")))));

        List<WfNodeDto> nodes = service.listDtoByWfId(WORKFLOW_ID);

        assertEquals("secret", nodes.get(0).getNodeConfig().get("sender").get("password").asText());
    }

    @Test
    void listingKeepsAnUndecryptablePasswordAsItIs() {
        when(nodeMapper.selectList(any())).thenReturn(List.of(node("mail", MAIL_COMPONENT_ID, mailConfig(CredentialCipher.PREFIX + "not-a-valid-cipher"))));

        List<WfNodeDto> nodes = service.listDtoByWfId(WORKFLOW_ID);

        assertEquals(CredentialCipher.PREFIX + "not-a-valid-cipher", nodes.get(0).getNodeConfig().get("sender").get("password").asText());
    }

    @Test
    void copyingWithoutInaccessibleValuesStoresNone() {
        WorkflowNode mail = node("mail", MAIL_COMPONENT_ID, mailConfig(AesUtil.encrypt("secret")));
        WorkflowNode http = node("http", HTTP_COMPONENT_ID,
                "{\"headers\":[{\"name\":\"Authorization\",\"value\":\"Bearer token\"},"
                        + "{\"name\":\"Content-Type\",\"value\":\"application/json\"}]}");
        when(nodeMapper.selectList(any())).thenReturn(List.of(mail, http));

        WorkflowNodeService.CopyResult result = service.copyByWorkflowId(WORKFLOW_ID, TARGET_WORKFLOW_ID, false);

        List<WorkflowNode> copies = insertedNodes();
        assertFalse(copies.get(0).getNodeConfig().get("sender").has("password"));
        assertEquals("Authorization", copies.get(1).getNodeConfig().get("headers").get(0).get("name").asText());
        assertEquals("", copies.get(1).getNodeConfig().get("headers").get(0).get("value").asText());
        assertEquals("application/json", copies.get(1).getNodeConfig().get("headers").get(1).get("value").asText());
        assertEquals("Bearer token", http.getNodeConfig().get("headers").get(0).get("value").asText());
        assertTrue(mail.getNodeConfig().get("sender").has("password"));
        assertEquals(Set.of("mail", "http"), result.clearedInaccessibleValues().keySet());
        assertEquals(WfComponentNameEnum.MAIL_SEND, result.clearedInaccessibleValues().get("mail").componentName());
        assertEquals(WfComponentNameEnum.HTTP_REQUEST, result.clearedInaccessibleValues().get("http").componentName());
    }

    @Test
    void whitelistedHeaderValuesSurviveACopyWithoutAWarning() {
        WorkflowNode http = node("http", HTTP_COMPONENT_ID,
                "{\"headers\":[{\"name\":\"Content-Type\",\"value\":\"application/json\"},"
                        + "{\"name\":\"ACCEPT\",\"value\":\"application/json\"}]}");
        when(nodeMapper.selectList(any())).thenReturn(List.of(http));

        WorkflowNodeService.CopyResult result = service.copyByWorkflowId(WORKFLOW_ID, TARGET_WORKFLOW_ID, false);

        ObjectNode copiedConfig = insertedNodes().get(0).getNodeConfig();
        assertEquals("application/json", copiedConfig.get("headers").get(0).get("value").asText());
        assertEquals("application/json", copiedConfig.get("headers").get(1).get("value").asText());
        assertTrue(result.clearedInaccessibleValues().isEmpty());
    }

    @Test
    void copyingWithInaccessibleValuesStoresTheValuesAsIs() {
        String cipher = AesUtil.encrypt("secret");
        when(nodeMapper.selectList(any())).thenReturn(List.of(node("mail", MAIL_COMPONENT_ID, mailConfig(cipher))));

        WorkflowNodeService.CopyResult result = service.copyByWorkflowId(WORKFLOW_ID, TARGET_WORKFLOW_ID, true);

        assertEquals(cipher, insertedNodes().get(0).getNodeConfig().get("sender").get("password").asText());
        assertTrue(result.clearedInaccessibleValues().isEmpty());
    }

    @Test
    void aNodeWithoutValuesToClearIsNotReportedAsCleared() {
        when(nodeMapper.selectList(any())).thenReturn(List.of(
                node("mail", MAIL_COMPONENT_ID, mailConfig("")),
                node("answer", LLM_COMPONENT_ID, "{\"prompt\":\"Summarize {var}\"}")));

        WorkflowNodeService.CopyResult result = service.copyByWorkflowId(WORKFLOW_ID, TARGET_WORKFLOW_ID, false);

        assertTrue(result.clearedInaccessibleValues().isEmpty());
    }

    @Test
    void copyingDropsAKnowledgeBaseTheCopierCannotRead() {
        when(nodeMapper.selectList(any())).thenReturn(List.of(
                node("kb", KNOWLEDGE_COMPONENT_ID, knowledgeBaseConfig("kb-uuid", "alice's kb"))));
        doThrow(new BaseException(ErrorEnum.A_DATA_NOT_FOUND))
                .when(knowledgeBaseService).checkReadPrivilege(copier, "kb-uuid");

        WorkflowNodeService.CopyResult result = service.copyByWorkflowId(WORKFLOW_ID, TARGET_WORKFLOW_ID, false, copier);

        ObjectNode copiedConfig = insertedNodes().get(0).getNodeConfig();
        assertEquals("", copiedConfig.get("knowledge_base_uuid").asText());
        assertEquals("", copiedConfig.get("knowledge_base_name").asText());
        assertEquals(0.6, copiedConfig.get("score").asDouble());
        assertEquals(Set.of("kb"), result.clearedInaccessibleValues().keySet());
        assertEquals(WfComponentNameEnum.KNOWLEDGE_RETRIEVER, result.clearedInaccessibleValues().get("kb").componentName());
    }

    @Test
    void copyingKeepsAKnowledgeBaseTheCopierCanRead() {
        when(nodeMapper.selectList(any())).thenReturn(List.of(
                node("kb", KNOWLEDGE_COMPONENT_ID, knowledgeBaseConfig("kb-uuid", "shared kb"))));

        WorkflowNodeService.CopyResult result = service.copyByWorkflowId(WORKFLOW_ID, TARGET_WORKFLOW_ID, false, copier);

        ObjectNode copiedConfig = insertedNodes().get(0).getNodeConfig();
        assertEquals("kb-uuid", copiedConfig.get("knowledge_base_uuid").asText());
        assertEquals("shared kb", copiedConfig.get("knowledge_base_name").asText());
        assertTrue(result.clearedInaccessibleValues().isEmpty());
    }

    @Test
    void listingWithoutInaccessibleValuesKeepsTheKnowledgeBase() {
        when(nodeMapper.selectList(any())).thenReturn(List.of(
                node("kb", KNOWLEDGE_COMPONENT_ID, knowledgeBaseConfig("kb-uuid", "alice's kb"))));

        List<WfNodeDto> nodes = service.listDtoByWfId(WORKFLOW_ID, false);

        assertEquals("kb-uuid", nodes.get(0).getNodeConfig().get("knowledge_base_uuid").asText());
        assertEquals("alice's kb", nodes.get(0).getNodeConfig().get("knowledge_base_name").asText());
        verifyNoInteractions(knowledgeBaseService);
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
    void listingWithInaccessibleValuesSkipsNodesOfADisabledComponent() {
        when(componentService.getAllEnable()).thenReturn(List.of(component(LLM_COMPONENT_ID, "Answer")));
        String cipher = AesUtil.encrypt("secret");
        when(nodeMapper.selectList(any())).thenReturn(List.of(node("mail", MAIL_COMPONENT_ID, mailConfig(cipher))));

        List<WfNodeDto> nodes = service.listDtoByWfId(WORKFLOW_ID);

        assertEquals(cipher, nodes.get(0).getNodeConfig().get("sender").get("password").asText());
    }

    @Test
    void listingWithInaccessibleValuesSkipsNodesOfAMissingComponent() {
        when(componentService.getAllEnable()).thenReturn(List.of());
        when(componentService.getById(99L)).thenReturn(null);
        when(nodeMapper.selectList(any())).thenReturn(List.of(node("orphan", 99L, "{\"anything\":\"secret\"}")));

        List<WfNodeDto> nodes = service.listDtoByWfId(WORKFLOW_ID);

        assertEquals("secret", nodes.get(0).getNodeConfig().get("anything").asText());
    }

    @Test
    void savingANodeOfADisabledComponentSkipsEncryption() {
        when(componentService.getAllEnable()).thenReturn(List.of(component(LLM_COMPONENT_ID, "Answer")));

        service.createOrUpdateNodes(WORKFLOW_ID, List.of(dto("mail", MAIL_COMPONENT_ID, mailConfig("secret"))));

        assertEquals("secret", savedNodes().get(0).getNodeConfig().get("sender").get("password").asText());
    }

    @Test
    void savingANodeOfAMissingComponentSkipsEncryption() {
        when(componentService.getAllEnable()).thenReturn(List.of());
        when(componentService.getById(99L)).thenReturn(null);

        service.createOrUpdateNodes(WORKFLOW_ID, List.of(dto("orphan", 99L, "{\"anything\":\"secret\"}")));

        assertEquals("secret", savedNodes().get(0).getNodeConfig().get("anything").asText());
    }

    @Test
    void savingANodeOfAnEnabledComponentEncryptsTheMailPassword() {
        service.createOrUpdateNodes(WORKFLOW_ID, List.of(dto("mail", MAIL_COMPONENT_ID, mailConfig("secret"))));

        assertEquals("secret", CredentialCipher.decrypt(savedNodes().get(0).getNodeConfig().get("sender").get("password").asText()));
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

    private List<WorkflowNode> savedNodes() {
        ArgumentCaptor<WorkflowNode> captor = ArgumentCaptor.forClass(WorkflowNode.class);
        verify(nodeMapper, atLeast(0)).insertOrUpdate(captor.capture());
        return captor.getAllValues();
    }

    private static String mailConfig(String password) {
        return "{\"sender_type\":2,\"to_mails\":\"to@example.com\",\"subject\":\"subject\",\"content\":\"content\","
                + "\"sender\":{\"name\":\"mailer\",\"password\":\"" + password + "\",\"mail\":\"mailer@example.com\"},"
                + "\"smtp\":{\"host\":\"smtp.example.com\",\"port\":25}}";
    }

    private static String knowledgeBaseConfig(String kbUuid, String kbName) {
        return "{\"knowledge_base_uuid\":\"" + kbUuid + "\",\"knowledge_base_name\":\"" + kbName + "\","
                + "\"score\":0.6,\"top_n\":3,\"is_strict\":false}";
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

    private static WfNodeDto dto(String uuid, long componentId, String nodeConfig) {
        WfNodeDto node = new WfNodeDto();
        node.setUuid(uuid);
        node.setWorkflowId(WORKFLOW_ID);
        node.setWorkflowComponentId(componentId);
        node.setInputConfig((ObjectNode) JsonUtil.toJsonNode("{\"user_inputs\":[],\"ref_inputs\":[]}"));
        node.setNodeConfig((ObjectNode) JsonUtil.toJsonNode(nodeConfig));
        return node;
    }

    private static WorkflowComponent component(long id, String name) {
        WorkflowComponent component = new WorkflowComponent();
        component.setId(id);
        component.setName(name);
        return component;
    }

    private static User user(Long id) {
        User user = new User();
        user.setId(id);
        user.setIsAdmin(false);
        return user;
    }
}
