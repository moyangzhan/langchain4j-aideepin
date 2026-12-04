package com.moyz.adi.common.dto;

import lombok.Data;

/**
 * 重置密码确认页展示的账号信息（不含任何凭据）
 * <p>
 * Account details shown on the reset confirmation page; carries no credentials
 */
@Data
public class PasswordResetPreviewResp {

    /**
     * 待重置账号的名字
     * <p>
     * Display name of the account being reset
     */
    private String name;

    /**
     * 待重置账号的邮箱
     * <p>
     * Email of the account being reset
     */
    private String email;
}
