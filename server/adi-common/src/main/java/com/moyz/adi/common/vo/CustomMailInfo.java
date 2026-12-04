package com.moyz.adi.common.vo;

import lombok.Data;

@Data
public class CustomMailInfo {
    private String host;
    private Integer port;
    private String senderName;
    private String senderMail;
    private String senderPassword;
    private String ccMails;
    private String toMails;
    private String subject;
    private String content;

    /**
     * 是否按 HTML 发送；为 true 时 content 必须是 HTML 片段
     * <p>
     * Whether to send the content as HTML; when true the content must be an HTML fragment
     */
    private boolean html;
}
