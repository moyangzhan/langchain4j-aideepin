package com.moyz.adi.common.security.credential;

import com.moyz.adi.common.dto.mcp.McpCommonParam;
import com.moyz.adi.common.dto.mcp.UserMcpCustomizedParam;
import com.moyz.adi.common.entity.Character;
import com.moyz.adi.common.entity.KnowledgeBase;
import com.moyz.adi.common.entity.Mcp;
import com.moyz.adi.common.entity.ModelPlatform;
import com.moyz.adi.common.entity.UserExtApiKey;
import com.moyz.adi.common.entity.UserMcp;
import com.moyz.adi.common.entity.Workflow;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.mapper.CharacterMapper;
import com.moyz.adi.common.mapper.KnowledgeBaseMapper;
import com.moyz.adi.common.mapper.McpMapper;
import com.moyz.adi.common.mapper.UserExtApiKeyMapper;
import com.moyz.adi.common.mapper.UserMcpMapper;
import com.moyz.adi.common.mapper.WorkflowMapper;
import com.moyz.adi.common.mapper.WorkflowNodeMapper;
import com.moyz.adi.common.service.ModelPlatformService;
import com.moyz.adi.common.service.SysConfigService;
import com.moyz.adi.common.service.WorkflowComponentService;
import com.moyz.adi.common.util.AesUtil;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.workflow.node.mailsender.MailSendNodeConfig;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;
import tools.jackson.databind.node.ObjectNode;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * The invalid-credential inventory aggregates every surface whose stored credential
 * fails to decrypt under the active AES key; it comes back empty once nothing fails.
 */
class CredentialStatusServiceTest {

    private static final String OLD_AES_KEY = "0123456789abcdef";
    private static final String NEW_AES_KEY = "fedcba9876543210";

    private CredentialStatusService service;
    private ModelPlatformService modelPlatformService;
    private SysConfigService sysConfigService;
    private WorkflowComponentService workflowComponentService;
    private WorkflowNodeMapper workflowNodeMapper;
    private McpMapper mcpMapper;
    private UserMcpMapper userMcpMapper;
    private CharacterMapper characterMapper;
    private KnowledgeBaseMapper knowledgeBaseMapper;
    private WorkflowMapper workflowMapper;
    private UserExtApiKeyMapper userExtApiKeyMapper;
    private String previousAesKey;

    @BeforeEach
    void setUp() {
        previousAesKey = AesUtil.AES_KEY;
        AesUtil.AES_KEY = NEW_AES_KEY;
        service = new CredentialStatusService();
        modelPlatformService = mock(ModelPlatformService.class);
        sysConfigService = mock(SysConfigService.class);
        workflowComponentService = mock(WorkflowComponentService.class);
        workflowNodeMapper = mock(WorkflowNodeMapper.class);
        mcpMapper = mock(McpMapper.class);
        userMcpMapper = mock(UserMcpMapper.class);
        characterMapper = mock(CharacterMapper.class);
        knowledgeBaseMapper = mock(KnowledgeBaseMapper.class);
        workflowMapper = mock(WorkflowMapper.class);
        userExtApiKeyMapper = mock(UserExtApiKeyMapper.class);
        ReflectionTestUtils.setField(service, "modelPlatformService", modelPlatformService);
        ReflectionTestUtils.setField(service, "sysConfigService", sysConfigService);
        ReflectionTestUtils.setField(service, "workflowComponentService", workflowComponentService);
        ReflectionTestUtils.setField(service, "workflowNodeMapper", workflowNodeMapper);
        ReflectionTestUtils.setField(service, "mcpMapper", mcpMapper);
        ReflectionTestUtils.setField(service, "userMcpMapper", userMcpMapper);
        ReflectionTestUtils.setField(service, "characterMapper", characterMapper);
        ReflectionTestUtils.setField(service, "knowledgeBaseMapper", knowledgeBaseMapper);
        ReflectionTestUtils.setField(service, "workflowMapper", workflowMapper);
        ReflectionTestUtils.setField(service, "userExtApiKeyMapper", userExtApiKeyMapper);
    }

    @AfterEach
    void tearDown() {
        AesUtil.AES_KEY = previousAesKey;
    }

    @Test
    void aggregatesInvalidPlatformsAndConfigRows() {
        ModelPlatform invalid = new ModelPlatform();
        invalid.setName("openai");
        invalid.setCredentialDecryptFailed(true);
        ModelPlatform healthy = new ModelPlatform();
        healthy.setName("dashscope");
        when(modelPlatformService.listAll()).thenReturn(List.of(invalid, healthy));
        when(sysConfigService.listInvalidEncryptedKeys()).thenReturn(List.of("storage_location_ali_oss"));
        stubNoOtherSurfaceInvalid();

        List<CredentialInvalidItem> items = service.listInvalidItems();

        assertEquals(2, items.size());
        assertEquals(CredentialStatusService.TYPE_MODEL_PLATFORM, items.get(0).getType());
        assertEquals("openai", items.get(0).getName());
        assertEquals(CredentialStatusService.TYPE_SYS_CONFIG, items.get(1).getType());
        assertEquals("storage_location_ali_oss", items.get(1).getName());
    }

    @Test
    void aggregatesUndecryptableMailPassword() {
        stubNoOtherSurfaceInvalid();
        WorkflowComponent mailComponent = new WorkflowComponent();
        mailComponent.setId(5L);
        mailComponent.setName("MailSend");
        when(workflowComponentService.list()).thenReturn(List.of(mailComponent));
        when(workflowNodeMapper.selectList(any())).thenReturn(List.of(mailNode(5L, oldPrefixed("mail-pwd"))));

        List<CredentialInvalidItem> items = service.listInvalidItems();

        assertTrue(items.stream().anyMatch(item -> CredentialStatusService.TYPE_MAIL_PASSWORD.equals(item.getType())));
    }

    @Test
    void bareMailPasswordFailingTheLegacyRouteIsTreatedAsPlaintext() {
        stubNoOtherSurfaceInvalid();
        WorkflowComponent mailComponent = new WorkflowComponent();
        mailComponent.setId(5L);
        mailComponent.setName("MailSend");
        when(workflowComponentService.list()).thenReturn(List.of(mailComponent));
        when(workflowNodeMapper.selectList(any()))
                .thenReturn(List.of(mailNode(5L, AesUtil.encrypt("old-key-password", OLD_AES_KEY))));

        List<CredentialInvalidItem> items = service.listInvalidItems();

        assertTrue(items.isEmpty());
    }

    @Test
    void aggregatesUndecryptableMcpParams() {
        stubNoOtherSurfaceInvalid();
        UserMcp row = new UserMcp();
        row.setId(1L);
        row.setMcpCustomizedParams(List.of(encryptedUserParam(oldEncrypted("mcp-secret"))));
        when(userMcpMapper.selectList(any())).thenReturn(List.of(row));

        List<CredentialInvalidItem> items = service.listInvalidItems();

        assertTrue(items.stream().anyMatch(item -> CredentialStatusService.TYPE_MCP_PARAMS.equals(item.getType())));
    }

    @Test
    void aggregatesUndecryptableMcpPresetParams() {
        stubNoOtherSurfaceInvalid();
        Mcp mcp = new Mcp();
        mcp.setId(1L);
        McpCommonParam param = new McpCommonParam();
        param.setName("key");
        param.setValue(oldEncrypted("preset-secret"));
        param.setEncrypted(true);
        mcp.setPresetParams(List.of(param));
        when(mcpMapper.selectList(any())).thenReturn(List.of(mcp));

        List<CredentialInvalidItem> items = service.listInvalidItems();

        assertTrue(items.stream().anyMatch(item -> CredentialStatusService.TYPE_MCP_PRESET_PARAMS.equals(item.getType())));
    }

    @Test
    void aggregatesUndecryptableExtApiKey() {
        stubNoOtherSurfaceInvalid();
        Character character = new Character();
        character.setId(1L);
        character.setApiKey(oldPrefixed("ext-abc123"));
        when(characterMapper.selectList(any())).thenReturn(List.of(character));

        List<CredentialInvalidItem> items = service.listInvalidItems();

        assertTrue(items.stream().anyMatch(item -> CredentialStatusService.TYPE_EXT_API_KEY.equals(item.getType())));
    }

    @Test
    void emptyWhenNothingIsInvalid() {
        stubNoOtherSurfaceInvalid();
        when(modelPlatformService.listAll()).thenReturn(List.of());
        when(sysConfigService.listInvalidEncryptedKeys()).thenReturn(List.of());

        assertEquals(0, service.listInvalidItems().size());
    }

    private void stubNoOtherSurfaceInvalid() {
        when(workflowComponentService.list()).thenReturn(List.of());
        when(workflowNodeMapper.selectList(any())).thenReturn(List.of());
        when(mcpMapper.selectList(any())).thenReturn(List.of());
        when(userMcpMapper.selectList(any())).thenReturn(List.of());
        when(characterMapper.selectList(any())).thenReturn(List.of());
        when(knowledgeBaseMapper.selectList(any())).thenReturn(List.of());
        when(workflowMapper.selectList(any())).thenReturn(List.of());
        when(userExtApiKeyMapper.selectList(any())).thenReturn(List.of());
    }

    private String oldEncrypted(String plaintext) {
        return AesUtil.encrypt(plaintext, OLD_AES_KEY);
    }

    private String oldPrefixed(String plaintext) {
        return CredentialCipher.PREFIX + oldEncrypted(plaintext);
    }

    private WorkflowNode mailNode(Long componentId, String password) {
        MailSendNodeConfig config = new MailSendNodeConfig();
        MailSendNodeConfig.SenderInfo sender = new MailSendNodeConfig.SenderInfo();
        sender.setPassword(password);
        config.setSender(sender);
        WorkflowNode node = new WorkflowNode();
        node.setId(1L);
        node.setWorkflowComponentId(componentId);
        node.setNodeConfig((ObjectNode) JsonUtil.classToJsonNode(config));
        return node;
    }

    private UserMcpCustomizedParam encryptedUserParam(String value) {
        UserMcpCustomizedParam param = new UserMcpCustomizedParam();
        param.setName("apiKey");
        param.setValue(value);
        param.setEncrypted(true);
        return param;
    }
}
