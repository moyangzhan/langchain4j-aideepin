package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.WorkflowComponentMapper;
import com.moyz.adi.common.mapper.WorkflowNodeMapper;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.util.AesUtil;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import com.moyz.adi.common.workflow.WfComponentNameEnum;
import com.moyz.adi.common.workflow.node.mailsender.MailSendNodeConfig;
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
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * The mail node password follows the unified enc:v1: format:
 * encrypted with the prefix on save for an enabled component,
 * skipped for a missing or disabled one, never prefixed twice,
 * and read back as plaintext with bare values passing through untouched.
 */
class WorkflowNodeServiceCredentialTest {

    private static final String AES_KEY = "0123456789abcdef";

    private WorkflowNodeService service;
    private WorkflowComponentMapper componentMapper;
    private WorkflowNodeMapper nodeMapper;
    private String previousAesKey;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), WorkflowNode.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), WorkflowComponent.class);
        previousAesKey = AesUtil.AES_KEY;
        AesUtil.AES_KEY = AES_KEY;
        service = new WorkflowNodeService();
        WorkflowComponentService componentService = new WorkflowComponentService();
        componentMapper = mock(WorkflowComponentMapper.class);
        when(componentMapper.selectList(any())).thenReturn(List.of());
        ReflectionTestUtils.setField(componentService, "baseMapper", componentMapper);
        ReflectionTestUtils.setField(componentService, "entityClass", WorkflowComponent.class);
        ReflectionTestUtils.setField(service, "workflowComponentService", componentService);
        ReflectionTestUtils.setField(service, "entityClass", WorkflowNode.class);
        nodeMapper = mock(WorkflowNodeMapper.class);
        ReflectionTestUtils.setField(service, "baseMapper", nodeMapper);
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any()))
                .thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
    }

    @AfterEach
    void tearDown() {
        AesUtil.AES_KEY = previousAesKey;
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void encryptsOnSaveWithThePrefixForAnEnabledComponent() {
        stubEnabledComponent();
        WorkflowNode node = node("smtp-pass");

        ReflectionTestUtils.invokeMethod(service, "checkAndEncrypt", node);

        String stored = passwordOf(node);
        assertTrue(stored.startsWith(CredentialCipher.PREFIX));
        assertEquals("smtp-pass", CredentialCipher.decrypt(stored));
    }

    @Test
    void resaveDoesNotPrefixTwice() {
        stubEnabledComponent();
        String already = CredentialCipher.encryptIfNeeded("smtp-pass");
        WorkflowNode node = node(already);

        ReflectionTestUtils.invokeMethod(service, "checkAndEncrypt", node);

        assertEquals(already, passwordOf(node));
    }

    @Test
    void missingComponentSkipsEncryption() {
        WorkflowNode node = node("smtp-pass");

        ReflectionTestUtils.invokeMethod(service, "checkAndEncrypt", node);

        assertEquals("smtp-pass", passwordOf(node));
    }

    @Test
    void decryptRoutesPrefixedAndBareValuesAndPassesPlaintextThrough() {
        stubEnabledComponent();
        WorkflowNode encrypted = node(CredentialCipher.encryptIfNeeded("smtp-pass"));
        WorkflowNode legacyBare = node(AesUtil.encrypt("smtp-pass"));
        WorkflowNode bare = node("legacy-plain");

        ReflectionTestUtils.invokeMethod(service, "checkAndDecrypt", encrypted);
        ReflectionTestUtils.invokeMethod(service, "checkAndDecrypt", legacyBare);
        ReflectionTestUtils.invokeMethod(service, "checkAndDecrypt", bare);

        assertEquals("smtp-pass", passwordOf(encrypted));
        assertEquals("smtp-pass", passwordOf(legacyBare));
        assertEquals("legacy-plain", passwordOf(bare));
    }

    @Test
    void undecryptableValueKeepsTheStoredValue() {
        stubEnabledComponent();
        String garbage = CredentialCipher.PREFIX + "not-a-valid-cipher";
        WorkflowNode node = node(garbage);

        ReflectionTestUtils.invokeMethod(service, "checkAndDecrypt", node);

        assertEquals(garbage, passwordOf(node));
    }

    @Test
    void blankPasswordSaveIsRejectedWhenTheStoredPasswordCannotBeDecrypted() {
        stubEnabledComponent();
        WorkflowNode incoming = node("");
        incoming.setWorkflowId(9L);
        WorkflowNode stored = node(CredentialCipher.encryptIfNeeded("smtp-pass"));
        stored.setWorkflowId(9L);
        when(nodeMapper.selectOne(any())).thenReturn(stored);
        AesUtil.AES_KEY = "fedcba9876543210";

        BaseException exception = assertThrows(BaseException.class,
                () -> ReflectionTestUtils.invokeMethod(service, "checkAndEncrypt", incoming));

        assertEquals("A0085", exception.getCode());
    }

    private void stubEnabledComponent() {
        WorkflowComponent component = new WorkflowComponent();
        component.setId(1L);
        component.setName(WfComponentNameEnum.MAIL_SEND.getName());
        when(componentMapper.selectList(any())).thenReturn(List.of(component));
    }

    private WorkflowNode node(String password) {
        MailSendNodeConfig config = new MailSendNodeConfig();
        MailSendNodeConfig.SenderInfo sender = new MailSendNodeConfig.SenderInfo();
        sender.setPassword(password);
        config.setSender(sender);
        WorkflowNode node = new WorkflowNode();
        node.setId(1L);
        node.setWorkflowComponentId(1L);
        node.setNodeConfig((ObjectNode) JsonUtil.classToJsonNode(config));
        return node;
    }

    private String passwordOf(WorkflowNode node) {
        MailSendNodeConfig config = JsonUtil.fromJson(node.getNodeConfig(), MailSendNodeConfig.class);
        return config.getSender().getPassword();
    }
}
