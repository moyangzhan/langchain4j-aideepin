package com.moyz.adi.common.credential;

import jakarta.validation.constraints.NotBlank;
import lombok.Data;

@Data
public class CredentialReEncryptReq {
    @NotBlank
    private String oldKey;
}
