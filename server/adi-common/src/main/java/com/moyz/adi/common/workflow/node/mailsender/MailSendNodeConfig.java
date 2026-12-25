package com.moyz.adi.common.workflow.node.mailsender;

import com.fasterxml.jackson.annotation.JsonProperty;
import jakarta.validation.constraints.Max;
import jakarta.validation.constraints.Min;
import jakarta.validation.constraints.NotBlank;
import lombok.Data;

import static com.moyz.adi.common.cosntant.AdiConstant.WorkflowConstant.MAIL_SENDER_TYPE_CUSTOM;
import static com.moyz.adi.common.cosntant.AdiConstant.WorkflowConstant.MAIL_SENDER_TYPE_SYS;

@Data
public class MailSendNodeConfig {

    // 1: system sender, 2: custom sender
    @Min(MAIL_SENDER_TYPE_SYS)
    @Max(MAIL_SENDER_TYPE_CUSTOM)
    @JsonProperty("sender_type")
    private int senderType;

    // multiple addresses, comma-separated
    @JsonProperty("cc_mails")
    private String ccMails;

    // multiple addresses, comma-separated
    @NotBlank
    @JsonProperty("to_mails")
    private String toMails;

    @NotBlank
    private String subject;

    @NotBlank
    private String content;

    private SenderInfo sender;

    private SmtpInfo smtp;

    /**
     * The custom sender account, used when sender_type is 2.
     */
    @Data
    public static class SenderInfo {
        private String name;
        private String password;
        private String mail;
    }

    /**
     * The SMTP server the custom sender connects to; judged by the egress policy.
     */
    @Data
    public static class SmtpInfo {
        private String host;
        private int port;
    }
}
