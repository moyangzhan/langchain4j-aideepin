package com.moyz.adi.common.security.credential;

import jakarta.validation.constraints.NotBlank;
import lombok.Data;

@Data
public class CredentialReEncryptReq {
    @NotBlank
    private String oldKey;
}
