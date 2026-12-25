package com.moyz.adi.common.workflow.node.mailsender;

import com.moyz.adi.common.dto.workflow.WfNodeWarning;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;
import tools.jackson.databind.node.ObjectNode;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Pins the mail send node's egress guard: a custom sender may not target non-public
 * addresses, and the same rules run at save time and before the connection goes out.
 */
class MailSendEgressTest {

    @BeforeEach
    void setUp() {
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
    void saveTimeCheckRefusesAnInternalIpLiteral() {
        WfNodeWarning warning = MailSendGuard.checkOnSave(
                nodeConfig("{\"host\":\"10.0.0.5\",\"port\":465}", 2), componentConfig("{}"));

        assertNotNull(warning);
        assertEquals("10.0.0.5:465", warning.getTarget());
        assertNotNull(warning.getReason());
    }

    @Test
    void saveTimeCheckLetsAPublicHostNamePass() {
        assertNull(MailSendGuard.checkOnSave(
                nodeConfig("{\"host\":\"smtp.example.com\",\"port\":465}", 2), componentConfig("{}")));
    }

    @Test
    void saveTimeCheckSkipsTheSystemSender() {
        assertNull(MailSendGuard.checkOnSave(
                nodeConfig("{\"host\":\"10.0.0.5\",\"port\":465}", 1), componentConfig("{}")));
    }

    @Test
    void saveTimeCheckHonorsTheConfiguredScope() {
        assertNull(MailSendGuard.checkOnSave(
                nodeConfig("{\"host\":\"10.0.0.5\",\"port\":465}", 2), componentConfig("{\"acl_request_scope\":\"all\"}")));
    }

    @Test
    void runtimeCheckRejectsAnInternalTarget() {
        BaseException exception = assertThrows(BaseException.class,
                () -> MailSendGuard.checkEgressTarget(componentConfig("{}"), smtp("10.0.0.5", 465)));

        assertEquals(ErrorEnum.A_WF_MAIL_TARGET_BLOCKED.getCode(), exception.getCode());
    }

    @Test
    void runtimeCheckRejectsJdkShorthandLiterals() {
        assertThrows(BaseException.class,
                () -> MailSendGuard.checkEgressTarget(componentConfig("{}"), smtp("127.1", 465)));
    }

    @Test
    void runtimeCheckLetsAPublicIpPass() {
        assertDoesNotThrow(() -> MailSendGuard.checkEgressTarget(componentConfig("{}"), smtp("1.2.3.4", 465)));
    }

    @Test
    void runtimeCheckRejectsWhenTheProtocolSetIsEmpty() {
        BaseException exception = assertThrows(BaseException.class,
                () -> MailSendGuard.checkEgressTarget(componentConfig("{\"acl_allow_protocols\":[]}"),
                        smtp("8.8.8.8", 465)));

        assertEquals(ErrorEnum.A_WF_MAIL_TARGET_BLOCKED.getCode(), exception.getCode());
    }

    private static ObjectNode nodeConfig(String smtpJson, int senderType) {
        return (ObjectNode) JsonUtil.toJsonNode("{\"sender_type\":" + senderType
                + ",\"to_mails\":\"user@example.com\",\"subject\":\"s\",\"content\":\"c\",\"smtp\":" + smtpJson + "}");
    }

    private static ObjectNode componentConfig(String json) {
        return (ObjectNode) JsonUtil.toJsonNode(json);
    }

    private static MailSendNodeConfig.SmtpInfo smtp(String host, int port) {
        MailSendNodeConfig.SmtpInfo info = new MailSendNodeConfig.SmtpInfo();
        info.setHost(host);
        info.setPort(port);
        return info;
    }
}
