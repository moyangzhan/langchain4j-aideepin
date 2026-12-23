package com.moyz.adi.common.dto;

import lombok.Data;

@Data
public class SysConfigDto {
    private String name;
    private String value;

    /**
     * Set when the stored value of an encrypted config row fails to decrypt (transient,
     * never persisted).
     */
    private Boolean credentialDecryptFailed;
}
