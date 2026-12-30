package com.moyz.adi.common.security.credential;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.dto.mcp.McpCommonParam;
import com.moyz.adi.common.dto.mcp.UserMcpCustomizedParam;
import com.moyz.adi.common.entity.Character;
import com.moyz.adi.common.entity.KnowledgeBase;
import com.moyz.adi.common.entity.Mcp;
import com.moyz.adi.common.entity.ModelPlatform;
import com.moyz.adi.common.entity.SysConfig;
import com.moyz.adi.common.entity.UserExtApiKey;
import com.moyz.adi.common.entity.UserMcp;
import com.moyz.adi.common.entity.Workflow;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.enums.SysLogScene;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.CharacterMapper;
import com.moyz.adi.common.mapper.KnowledgeBaseMapper;
import com.moyz.adi.common.mapper.McpMapper;
import com.moyz.adi.common.mapper.ModelPlatformMapper;
import com.moyz.adi.common.mapper.SysConfigMapper;
import com.moyz.adi.common.mapper.UserExtApiKeyMapper;
import com.moyz.adi.common.mapper.UserMcpMapper;
import com.moyz.adi.common.mapper.WorkflowMapper;
import com.moyz.adi.common.mapper.WorkflowNodeMapper;
import com.moyz.adi.common.service.SysConfigService;
import com.moyz.adi.common.service.SysLogService;
import com.moyz.adi.common.service.WorkflowComponentService;
import com.moyz.adi.common.util.AesUtil;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import com.moyz.adi.common.workflow.node.mailsender.MailSendNodeConfig;
import org.mockito.ArgumentCaptor;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;
import tools.jackson.databind.node.ObjectNode;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.contains;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * The re-encryption sweep rewrites a stored credential only when it decrypts under the old key;
 * values that already decrypt under the active key count as skipped,
 * undecryptable ones count as failed,
 * and the read-only preview reports the same classification without writing.
 */
class CredentialReEncryptServiceTest {

    private static final String OLD_AES_KEY = "0123456789abcdef";
    private static final String NEW_AES_KEY = "fedcba9876543210";

    private CredentialReEncryptService service;
    private ModelPlatformMapper modelPlatformMapper;
    private SysConfigMapper sysConfigMapper;
    private WorkflowNodeMapper workflowNodeMapper;
    private WorkflowComponentService workflowComponentService;
    private UserMcpMapper userMcpMapper;
    private McpMapper mcpMapper;
    private CharacterMapper characterMapper;
    private KnowledgeBaseMapper knowledgeBaseMapper;
    private WorkflowMapper workflowMapper;
    private UserExtApiKeyMapper userExtApiKeyMapper;
    private SysLogService sysLogService;
    private CredentialChangeMonitor credentialChangeMonitor;
    private SysConfigService sysConfigService;
    private String previousAesKey;

    @BeforeEach
    void setUp() {
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(anyString(), any(), any(), any())).thenAnswer(inv -> inv.getArgument(0));
        when(messageSource.getMessage(anyString(), any(), any())).thenAnswer(inv -> inv.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), ModelPlatform.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), SysConfig.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), WorkflowNode.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), UserMcp.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), Mcp.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), Character.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), KnowledgeBase.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), Workflow.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), UserExtApiKey.class);
        previousAesKey = AesUtil.AES_KEY;
        AesUtil.AES_KEY = NEW_AES_KEY;
        service = new CredentialReEncryptService();
        modelPlatformMapper = mock(ModelPlatformMapper.class);
        sysConfigMapper = mock(SysConfigMapper.class);
        workflowNodeMapper = mock(WorkflowNodeMapper.class);
        workflowComponentService = mock(WorkflowComponentService.class);
        userMcpMapper = mock(UserMcpMapper.class);
        mcpMapper = mock(McpMapper.class);
        when(mcpMapper.selectList(any())).thenReturn(List.of());
        characterMapper = mock(CharacterMapper.class);
        knowledgeBaseMapper = mock(KnowledgeBaseMapper.class);
        workflowMapper = mock(WorkflowMapper.class);
        userExtApiKeyMapper = mock(UserExtApiKeyMapper.class);
        ReflectionTestUtils.setField(service, "modelPlatformMapper", modelPlatformMapper);
        ReflectionTestUtils.setField(service, "sysConfigMapper", sysConfigMapper);
        ReflectionTestUtils.setField(service, "workflowNodeMapper", workflowNodeMapper);
        ReflectionTestUtils.setField(service, "workflowComponentService", workflowComponentService);
        ReflectionTestUtils.setField(service, "userMcpMapper", userMcpMapper);
        ReflectionTestUtils.setField(service, "mcpMapper", mcpMapper);
        ReflectionTestUtils.setField(service, "characterMapper", characterMapper);
        ReflectionTestUtils.setField(service, "knowledgeBaseMapper", knowledgeBaseMapper);
        ReflectionTestUtils.setField(service, "workflowMapper", workflowMapper);
        ReflectionTestUtils.setField(service, "userExtApiKeyMapper", userExtApiKeyMapper);
        sysLogService = mock(SysLogService.class);
        ReflectionTestUtils.setField(service, "sysLogService", sysLogService);
        credentialChangeMonitor = mock(CredentialChangeMonitor.class);
        ReflectionTestUtils.setField(service, "credentialChangeMonitor", credentialChangeMonitor);
        sysConfigService = mock(SysConfigService.class);
        ReflectionTestUtils.setField(service, "sysConfigService", sysConfigService);
    }

    @AfterEach
    void tearDown() {
        AesUtil.AES_KEY = previousAesKey;
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void reencryptRejectsInvalidOldKeys() {
        assertThrows(BaseException.class, () -> service.reencrypt(null));
        assertThrows(BaseException.class, () -> service.reencrypt("short"));
        assertThrows(BaseException.class, () -> service.reencrypt(NEW_AES_KEY));
        assertThrows(BaseException.class, () -> service.preview(NEW_AES_KEY));
    }

    @Test
    void previewMatchesReencryptCountsAndWritesNothing() {
        ModelPlatform platform = platform("openai", oldPrefixed("sk-live-key"));
        when(modelPlatformMapper.selectList(any())).thenReturn(List.of(platform));

        CredentialReEncryptResult preview = service.preview(OLD_AES_KEY);

        assertEquals(1, preview.getModelPlatforms());
        verify(modelPlatformMapper, never()).updateById(any(ModelPlatform.class));
        verify(sysLogService, never()).recordForCurrentUser(any(), any(), any(), any(), anyInt());
        verify(sysConfigService, never()).refreshAndNotify(anyString());
        assertEquals(oldPrefixed("sk-live-key"), platform.getApiKey());

        CredentialReEncryptResult result = service.reencrypt(OLD_AES_KEY);

        assertEquals(preview.getModelPlatforms(), result.getModelPlatforms());
        assertEquals(preview.getSkipped(), result.getSkipped());
        assertEquals(preview.getFailed(), result.getFailed());
        verify(modelPlatformMapper, times(1)).updateById(any(ModelPlatform.class));
        verify(sysLogService).recordForCurrentUser(
                eq(SysLogScene.CREDENTIAL_REENCRYPT), any(), any(),
                eq("reencrypted=1 model_platforms=1 sys_configs=0 mail_passwords=0"
                        + " mcp_params=0 ext_api_keys=0 skipped=0 failed=0"), anyInt());
    }

    @Test
    void reencryptFailureLeavesAnAuditRowBeforeRethrowing() {
        ModelPlatform platform = platform("openai", oldPrefixed("sk-live-key"));
        when(modelPlatformMapper.selectList(any())).thenReturn(List.of(platform));
        when(modelPlatformMapper.updateById(any(ModelPlatform.class))).thenThrow(new RuntimeException("db down"));

        assertThrows(RuntimeException.class, () -> service.reencrypt(OLD_AES_KEY));

        verify(sysLogService).recordForCurrentUser(
                eq(SysLogScene.CREDENTIAL_REENCRYPT), any(), any(),
                contains("re-encryption failed before completion: RuntimeException: db down"), anyInt());
        verify(sysConfigService, never()).refreshAndNotify(anyString());
    }

    @Test
    void oldKeyLengthAndSameAsCurrentGetDistinctErrors() {
        BaseException tooShort = assertThrows(BaseException.class, () -> service.preview("abc"));
        assertEquals("A_OLD_AES_KEY_INVALID", tooShort.getInfo());

        BaseException sameAsCurrent = assertThrows(BaseException.class, () -> service.preview(AesUtil.AES_KEY));
        assertEquals("A_OLD_AES_KEY_SAME_AS_CURRENT", sameAsCurrent.getInfo());
    }

    @Test
    void classifyValuesAlreadyUnderTheActiveKeyAsSkippedAndUndecryptableOnesAsFailed() {
        ModelPlatform alreadyReencrypted = platform("openai", newPrefixed("sk-new"));
        ModelPlatform undecryptable = platform("dashscope", CredentialCipher.PREFIX + "not-base64-!!");
        when(modelPlatformMapper.selectList(any())).thenReturn(List.of(alreadyReencrypted, undecryptable));

        CredentialReEncryptResult result = service.reencrypt(OLD_AES_KEY);

        assertEquals(0, result.getModelPlatforms());
        assertEquals(1, result.getSkipped());
        assertEquals(1, result.getFailed());
        assertEquals(newPrefixed("sk-new"), alreadyReencrypted.getApiKey());
        verify(modelPlatformMapper, never()).updateById(any(ModelPlatform.class));
    }

    @Test
    void reencryptsModelPlatformAndSysConfigRows() {
        ModelPlatform platform = platform("openai", oldPrefixed("sk-live-key"));
        ModelPlatform plainPlatform = platform("dashscope", "sk-plain");
        when(modelPlatformMapper.selectList(any())).thenReturn(List.of(platform, plainPlatform));
        SysConfig ossRow = sysConfig(SysConfigService.ENCRYPTED_CONFIG_KEYS.iterator().next(), oldPrefixed("oss-json"));
        SysConfig localeRow = sysConfig("default_locale", "zh-CN");
        when(sysConfigMapper.selectList(any())).thenReturn(List.of(ossRow, localeRow));

        CredentialReEncryptResult result = service.reencrypt(OLD_AES_KEY);

        assertEquals(1, result.getModelPlatforms());
        assertEquals(1, result.getSysConfigs());
        ArgumentCaptor<ModelPlatform> platformCaptor = ArgumentCaptor.forClass(ModelPlatform.class);
        verify(modelPlatformMapper, times(1)).updateById(platformCaptor.capture());
        assertEquals(1L, platformCaptor.getValue().getId());
        assertNull(platformCaptor.getValue().getName());
        String platformKey = platformCaptor.getValue().getApiKey();
        assertEquals(CredentialCipher.PREFIX, platformKey.substring(0, CredentialCipher.PREFIX.length()));
        assertEquals("sk-live-key", AesUtil.decrypt(platformKey.substring(CredentialCipher.PREFIX.length())));
        ArgumentCaptor<SysConfig> configCaptor = ArgumentCaptor.forClass(SysConfig.class);
        verify(sysConfigMapper, times(1)).updateById(configCaptor.capture());
        assertEquals(1L, configCaptor.getValue().getId());
        assertNull(configCaptor.getValue().getName());
        String configValue = configCaptor.getValue().getValue();
        assertEquals(CredentialCipher.PREFIX, configValue.substring(0, CredentialCipher.PREFIX.length()));
        assertEquals("oss-json", AesUtil.decrypt(configValue.substring(CredentialCipher.PREFIX.length())));
        verify(sysConfigService).refreshAndNotify(AdiConstant.SysConfigKey.STORAGE_LOCATION_ALI_OSS);
        verify(sysConfigService).refreshAndNotify(AdiConstant.SysConfigKey.GOOGLE_SETTING);
    }

    @Test
    void reencryptsMailPasswordsThroughPrefixedAndBareValues() {
        WorkflowComponent mailComponent = new WorkflowComponent();
        mailComponent.setId(5L);
        mailComponent.setName("MailSend");
        WorkflowComponent otherComponent = new WorkflowComponent();
        otherComponent.setId(6L);
        otherComponent.setName("LlmChat");
        when(workflowComponentService.list()).thenReturn(List.of(mailComponent, otherComponent));
        WorkflowNode prefixedNode = mailNode(1L, 5L, oldPrefixed("mail-pwd"));
        WorkflowNode bareNode = mailNode(2L, 5L, oldEncrypted("mail-pwd2"));
        WorkflowNode otherNode = mailNode(3L, 6L, oldEncrypted("mail-pwd3"));
        WorkflowNode undecryptableNode = mailNode(4L, 5L, "not-base64-!!");
        when(workflowNodeMapper.selectList(any()))
                .thenReturn(List.of(prefixedNode, bareNode, otherNode, undecryptableNode));

        CredentialReEncryptResult result = service.reencrypt(OLD_AES_KEY);

        assertEquals(2, result.getMailPasswords());
        assertEquals(1, result.getSkipped());
        ArgumentCaptor<WorkflowNode> nodeCaptor = ArgumentCaptor.forClass(WorkflowNode.class);
        verify(workflowNodeMapper, times(2)).updateById(nodeCaptor.capture());
        assertNull(nodeCaptor.getValue().getTitle());
        assertEquals("mail-pwd", newEncryptedMailPassword(nodeCaptor.getAllValues().get(0)));
        assertEquals("mail-pwd2", newEncryptedMailPassword(nodeCaptor.getAllValues().get(1)));
        assertEquals(oldEncrypted("mail-pwd3"), mailPassword(otherNode));
        assertEquals("not-base64-!!", mailPassword(undecryptableNode));
    }

    @Test
    void reencryptsMcpParamsMarkedEncrypted() {
        UserMcpCustomizedParam encryptedParam = new UserMcpCustomizedParam();
        encryptedParam.setName("apiKey");
        encryptedParam.setValue(oldEncrypted("mcp-secret"));
        encryptedParam.setEncrypted(true);
        UserMcpCustomizedParam brokenParam = new UserMcpCustomizedParam();
        brokenParam.setName("broken");
        brokenParam.setValue("garbage-value");
        brokenParam.setEncrypted(true);
        UserMcpCustomizedParam plainParam = new UserMcpCustomizedParam();
        plainParam.setName("plain");
        plainParam.setValue("plain-value");
        plainParam.setEncrypted(false);
        UserMcpCustomizedParam newKeyParam = new UserMcpCustomizedParam();
        newKeyParam.setName("alreadyReencrypted");
        newKeyParam.setValue(AesUtil.encrypt("mcp-new", NEW_AES_KEY));
        newKeyParam.setEncrypted(true);
        UserMcp row = new UserMcp();
        row.setId(1L);
        row.setMcpCustomizedParams(List.of(encryptedParam, brokenParam, plainParam, newKeyParam));
        when(userMcpMapper.selectList(any())).thenReturn(List.of(row));

        CredentialReEncryptResult result = service.reencrypt(OLD_AES_KEY);

        assertEquals(1, result.getMcpParams());
        assertEquals(1, result.getSkipped());
        assertEquals(1, result.getFailed());
        assertTrue((Boolean.TRUE.equals(encryptedParam.getEncrypted())));
        assertEquals("mcp-secret", AesUtil.decrypt(String.valueOf(encryptedParam.getValue())));
        assertEquals("garbage-value", brokenParam.getValue());
        verify(userMcpMapper, times(1)).updateById(any(UserMcp.class));
    }

    @Test
    void reencryptsMcpPresetParamsMarkedEncrypted() {
        McpCommonParam encryptedParam = new McpCommonParam();
        encryptedParam.setName("key");
        encryptedParam.setValue(oldEncrypted("preset-secret"));
        encryptedParam.setEncrypted(true);
        McpCommonParam plainParam = new McpCommonParam();
        plainParam.setName("plain");
        plainParam.setValue("plain-value");
        plainParam.setEncrypted(false);
        Mcp row = new Mcp();
        row.setId(1L);
        row.setPresetParams(List.of(encryptedParam, plainParam));
        when(mcpMapper.selectList(any())).thenReturn(List.of(row));

        CredentialReEncryptResult result = service.reencrypt(OLD_AES_KEY);

        assertEquals(1, result.getMcpParams());
        assertEquals("preset-secret", AesUtil.decrypt(String.valueOf(encryptedParam.getValue())));
        assertEquals("plain-value", plainParam.getValue());
        ArgumentCaptor<Mcp> captor = ArgumentCaptor.forClass(Mcp.class);
        verify(mcpMapper, times(1)).updateById(captor.capture());
        assertNull(captor.getValue().getTitle());
    }

    @Test
    void reencryptsExtApiKeysAndSkipsNonCredentialValues() {
        Character character = extKeyRow(new Character(), oldEncrypted("ext-abc123"));
        character.setApiKeyHash("hash-abc1");
        KnowledgeBase knowledgeBase = extKeyRow(new KnowledgeBase(), "kb-plain-key");
        Workflow workflow = extKeyRow(new Workflow(), oldEncrypted("no-ext-prefix"));
        UserExtApiKey userKey = extKeyRow(new UserExtApiKey(), oldEncrypted("ext-def456"));
        when(characterMapper.selectList(any())).thenReturn(List.of(character));
        when(knowledgeBaseMapper.selectList(any())).thenReturn(List.of(knowledgeBase));
        when(workflowMapper.selectList(any())).thenReturn(List.of(workflow));
        when(userExtApiKeyMapper.selectList(any())).thenReturn(List.of(userKey));

        CredentialReEncryptResult result = service.reencrypt(OLD_AES_KEY);

        assertEquals(2, result.getExtApiKeys());
        assertEquals(1, result.getSkipped());
        assertEquals(1, result.getFailed());
        ArgumentCaptor<Character> characterCaptor = ArgumentCaptor.forClass(Character.class);
        verify(characterMapper).updateById(characterCaptor.capture());
        assertNull(characterCaptor.getValue().getTitle());
        assertNull(characterCaptor.getValue().getApiKeyHash());
        String characterStored = characterCaptor.getValue().getApiKey();
        assertEquals(CredentialCipher.PREFIX, characterStored.substring(0, CredentialCipher.PREFIX.length()));
        assertEquals("ext-abc123", AesUtil.decrypt(characterStored.substring(CredentialCipher.PREFIX.length())));
        ArgumentCaptor<UserExtApiKey> userKeyCaptor = ArgumentCaptor.forClass(UserExtApiKey.class);
        verify(userExtApiKeyMapper).updateById(userKeyCaptor.capture());
        assertNull(userKeyCaptor.getValue().getApiKeyHash());
        String userKeyStored = userKeyCaptor.getValue().getApiKey();
        assertEquals("ext-def456", AesUtil.decrypt(userKeyStored.substring(CredentialCipher.PREFIX.length())));
        verify(knowledgeBaseMapper, never()).updateById(any(KnowledgeBase.class));
        verify(workflowMapper, never()).updateById(any(Workflow.class));
    }

    private String oldEncrypted(String plaintext) {
        return AesUtil.encrypt(plaintext, OLD_AES_KEY);
    }

    private String oldPrefixed(String plaintext) {
        return CredentialCipher.PREFIX + oldEncrypted(plaintext);
    }

    private String newPrefixed(String plaintext) {
        return CredentialCipher.PREFIX + AesUtil.encrypt(plaintext, NEW_AES_KEY);
    }

    private ModelPlatform platform(String name, String apiKey) {
        ModelPlatform platform = new ModelPlatform();
        platform.setId(1L);
        platform.setName(name);
        platform.setApiKey(apiKey);
        platform.setIsDeleted(false);
        return platform;
    }

    private SysConfig sysConfig(String name, String value) {
        SysConfig config = new SysConfig();
        config.setId(1L);
        config.setName(name);
        config.setValue(value);
        config.setIsDeleted(false);
        return config;
    }

    private WorkflowNode mailNode(Long id, Long componentId, String password) {
        MailSendNodeConfig config = new MailSendNodeConfig();
        MailSendNodeConfig.SenderInfo sender = new MailSendNodeConfig.SenderInfo();
        sender.setPassword(password);
        config.setSender(sender);
        WorkflowNode node = new WorkflowNode();
        node.setId(id);
        node.setWorkflowComponentId(componentId);
        node.setNodeConfig((ObjectNode) JsonUtil.classToJsonNode(config));
        return node;
    }

    /**
     * A re-encrypted mail node stores the password as enc:v1 + ciphertext under the active key;
     * this decrypts it back to the plaintext it protects.
     */
    private String newEncryptedMailPassword(WorkflowNode node) {
        String stored = mailPassword(node);
        return AesUtil.decrypt(stored.substring(CredentialCipher.PREFIX.length()));
    }

    private String mailPassword(WorkflowNode node) {
        MailSendNodeConfig config = JsonUtil.fromJson(node.getNodeConfig(), MailSendNodeConfig.class);
        return config.getSender().getPassword();
    }

    private <T> T extKeyRow(T row, String storedValue) {
        ReflectionTestUtils.setField(row, "id", 1L);
        ReflectionTestUtils.setField(row, "apiKey", storedValue);
        return row;
    }
}
