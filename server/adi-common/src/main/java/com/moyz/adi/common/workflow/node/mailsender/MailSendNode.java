package com.moyz.adi.common.workflow.node.mailsender;

import com.moyz.adi.common.dto.workflow.WfNodeWarning;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.helper.AdiMailSender;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.util.SpringUtil;
import com.moyz.adi.common.vo.CustomMailInfo;
import com.moyz.adi.common.workflow.NodeProcessResult;
import com.moyz.adi.common.workflow.WfNodeState;
import com.moyz.adi.common.workflow.WfState;
import com.moyz.adi.common.workflow.WorkflowUtil;
import com.moyz.adi.common.workflow.data.NodeIOData;
import com.moyz.adi.common.workflow.metrics.MailMetrics;
import com.moyz.adi.common.workflow.node.AbstractWfNode;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import tools.jackson.databind.node.ObjectNode;

import java.util.ArrayList;
import java.util.List;
import java.util.regex.Pattern;

import static com.moyz.adi.common.cosntant.AdiConstant.WorkflowConstant.DEFAULT_OUTPUT_PARAM_NAME;
import static com.moyz.adi.common.cosntant.AdiConstant.WorkflowConstant.MAIL_SENDER_TYPE_CUSTOM;
import static com.moyz.adi.common.enums.ErrorEnum.*;

@Slf4j
public class MailSendNode extends AbstractWfNode {

    public MailSendNode(WorkflowComponent wfComponent, WorkflowNode node, WfState wfState, WfNodeState nodeState) {
        super(wfComponent, node, wfState, nodeState);
        state.setMetrics(new MailMetrics());
    }

    /**
     * Clears the sender password.
     * A system sender (sender_type 1) has no sender field,
     * and a sender that is not an object is left alone, so nothing is cleared in either case.
     *
     * @return true when a non-empty password was removed
     */
    public static boolean clearSensitiveValues(ObjectNode nodeConfig) {
        if (nodeConfig.get("sender") instanceof ObjectNode sender
                && sender.hasNonNull("password")
                && !sender.get("password").asText().isEmpty()) {
            sender.remove("password");
            return true;
        }
        return false;
    }

    public static WfNodeWarning checkOnSave(ObjectNode nodeConfig, ObjectNode componentConfig) {
        return MailSendGuard.checkOnSave(nodeConfig, componentConfig);
    }

    @Override
    protected NodeProcessResult onProcess() {
        MailSendNodeConfig nodeConfig = checkAndGetConfig(MailSendNodeConfig.class);
        int senderType = nodeConfig.getSenderType();
        String subject = WorkflowUtil.renderTemplate(nodeConfig.getSubject(), state.getInputs());
        String content = WorkflowUtil.renderTemplate(nodeConfig.getContent(), state.getInputs());
        String toMails = WorkflowUtil.renderTemplate(nodeConfig.getToMails(), state.getInputs());
        if (StringUtils.isBlank(toMails)) {
            log.warn("Mail send node configuration error 1, {}", state.getUuid());
            throw new BaseException(A_MAIL_RECEIVER_EMPTY);
        }
        toMails = String.join(",", filterValidMails(toMails));
        if (StringUtils.isBlank(toMails)) {
            log.warn("Mail send node configuration error 2, {}", state.getUuid());
            throw new BaseException(A_MAIL_RECEIVER_EMPTY);
        }
        String ccMails = StringUtils.defaultString(nodeConfig.getCcMails(), "");
        if (StringUtils.isNotBlank(ccMails)) {
            String cmails = WorkflowUtil.renderTemplate(nodeConfig.getCcMails(), state.getInputs());
            ccMails = String.join(",", filterValidMails(cmails));
        }
        if (senderType == MAIL_SENDER_TYPE_CUSTOM) {
            MailSendNodeConfig.SenderInfo senderInfo = nodeConfig.getSender();
            if (senderInfo == null) {
                log.warn("Mail send node configuration error 3, {}", state.getUuid());
                throw new BaseException(A_MAIL_SENDER_EMPTY);
            }
            if (StringUtils.isAnyBlank(senderInfo.getName(), senderInfo.getMail(), senderInfo.getPassword())) {
                log.warn("Mail send node configuration error 4, {}", state.getUuid());
                throw new BaseException(A_MAIL_SENDER_CONFIG_ERROR);
            }
            MailSendGuard.checkEgressTarget(wfComponent.getComponentConfig(), nodeConfig.getSmtp());
            AdiMailSender adiMailSender = SpringUtil.getBean(AdiMailSender.class);
            CustomMailInfo customMailInfo = new CustomMailInfo();
            setSmtpInfo(customMailInfo, nodeConfig.getSmtp());
            setSenderInfo(customMailInfo, senderInfo);
            setCustomMailInfo(customMailInfo, subject, content, toMails, ccMails);
            adiMailSender.customSend(customMailInfo);
        } else {
            AdiMailSender adiMailSender = SpringUtil.getBean(AdiMailSender.class);
            adiMailSender.send(subject, content, toMails, ccMails);
        }
        MailMetrics mailMetrics = (MailMetrics) state.getMetrics();
        mailMetrics.setRecipientCount(toMails.split(",").length);
        mailMetrics.setSendSuccess(true);
        NodeIOData output = NodeIOData.createByText(DEFAULT_OUTPUT_PARAM_NAME, "", "Email sent successfully");
        return NodeProcessResult.builder().content(List.of(output)).build();
    }

    private void setCustomMailInfo(CustomMailInfo customMailInfo, String subject, String content, String toMails, String ccMails) {
        customMailInfo.setToMails(toMails);
        customMailInfo.setCcMails(ccMails);
        customMailInfo.setSubject(subject);
        customMailInfo.setContent(content);
    }

    private void setSmtpInfo(CustomMailInfo customMailInfo, MailSendNodeConfig.SmtpInfo smtpInfo) {
        customMailInfo.setHost(smtpInfo.getHost());
        customMailInfo.setPort(smtpInfo.getPort());
    }

    private void setSenderInfo(CustomMailInfo customMailInfo, MailSendNodeConfig.SenderInfo senderInfo) {
        customMailInfo.setSenderName(senderInfo.getName());
        customMailInfo.setSenderMail(senderInfo.getMail());
        String password = senderInfo.getPassword();
        String decrypt = CredentialCipher.decrypt(password);
        customMailInfo.setSenderPassword(decrypt);
    }

    private List<String> filterValidMails(String mails) {
        List<String> validMails = new ArrayList<>();
        String[] mailArray = mails.split(",");
        for (String mail : mailArray) {
            if (checkMail(mail)) {
                validMails.add(mail);
            } else {
                log.warn("Invalid email address, ignored, {}", mail);
            }
        }
        return validMails;
    }

    private boolean checkMail(String mail) {
        return Pattern.compile("^(.+)@(\\S+)$").matcher(mail).matches();
    }
}
