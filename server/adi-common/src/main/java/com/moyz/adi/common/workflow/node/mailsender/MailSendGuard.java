package com.moyz.adi.common.workflow.node.mailsender;

import com.moyz.adi.common.dto.workflow.WfNodeWarning;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.security.acl.EgressAcl;
import com.moyz.adi.common.util.JsonUtil;
import org.apache.commons.lang3.StringUtils;
import tools.jackson.databind.node.ObjectNode;

import java.net.InetAddress;
import java.net.UnknownHostException;

import static com.moyz.adi.common.cosntant.AdiConstant.WorkflowConstant.MAIL_SENDER_TYPE_CUSTOM;
import static com.moyz.adi.common.enums.ErrorEnum.A_MAIL_SENDER_CONFIG_ERROR;
import static com.moyz.adi.common.enums.ErrorEnum.A_WF_MAIL_TARGET_BLOCKED;

/**
 * Guards the outbound connections of the mail send node.
 * The egress policy runs at save time and again before the connection goes out.
 */
public class MailSendGuard {

    /**
     * Static check run when a workflow is saved.
     * With a custom sender, checks the smtp target against every rule decidable without DNS;
     * when the host is itself an IP address, the decision is complete here,
     * so a denied or out-of-scope target is flagged at save time.
     * For host names, the IP rules are checked at run time, after resolution.
     * Never blocks the save, and skips an smtp config that is missing, non-custom, or has no host.
     *
     * @return the target and its reason when it will be refused, otherwise null
     */
    public static WfNodeWarning checkOnSave(ObjectNode nodeConfig, ObjectNode componentConfig) {
        MailSendNodeConfig config = JsonUtil.fromJson(nodeConfig, MailSendNodeConfig.class);
        if (null == config || MAIL_SENDER_TYPE_CUSTOM != config.getSenderType()
                || null == config.getSmtp() || StringUtils.isBlank(config.getSmtp().getHost())) {
            return null;
        }
        MailTargetAcl acl = MailTargetAcl.fromConfig(componentConfig);
        String host = config.getSmtp().getHost();
        int port = config.getSmtp().getPort();
        String target = host + ":" + port;
        EgressAcl.Denial denial = acl.checkWithoutDns(MailTargetAcl.SMTPS, host, port);
        return null == denial ? null : warning(target, denial.message());
    }

    /**
     * Checks the smtp target before the connection goes out.
     * The IPs are resolved with the JDK parser, the same one JavaMail uses at connect time,
     * so the verdict and the connection always agree; the host is resolved again inside JavaMail,
     * which offers no DNS hook, so a narrow re-resolution window remains.
     *
     * @throws BaseException A_WF_MAIL_TARGET_BLOCKED when the target is denied by the egress policy
     */
    static void checkEgressTarget(ObjectNode componentConfig, MailSendNodeConfig.SmtpInfo smtp) {
        if (null == smtp || StringUtils.isBlank(smtp.getHost()) || smtp.getPort() <= 0) {
            throw new BaseException(A_MAIL_SENDER_CONFIG_ERROR);
        }
        MailTargetAcl acl = MailTargetAcl.fromConfig(componentConfig);
        String host = smtp.getHost();
        int port = smtp.getPort();
        String target = host + ":" + port;
        EgressAcl.Denial denial = acl.checkWithoutDns(MailTargetAcl.SMTPS, host, port);
        if (null != denial) {
            throw new BaseException(A_WF_MAIL_TARGET_BLOCKED, target, denial.message());
        }
        InetAddress[] ips;
        try {
            ips = InetAddress.getAllByName(host);
        } catch (UnknownHostException e) {
            return;
        }
        // For a host that is itself an IP address,
        // checkWithoutDns has already completed this verdict,
        // and it is the only address-side verdict for a domain host.
        // The pass stays unconditional:
        // a host-type branch would skip the resolution and judge our parser's bytes,
        // while JavaMail connects the bytes the JDK parser produces.
        denial = acl.checkResolved(host, ips, acl.allowRuleCoversPort(port));
        if (null != denial) {
            throw new BaseException(A_WF_MAIL_TARGET_BLOCKED, target, denial.message());
        }
    }

    private static WfNodeWarning warning(String target, String reason) {
        WfNodeWarning warning = new WfNodeWarning();
        warning.setTarget(target);
        warning.setReason(reason);
        return warning;
    }
}
