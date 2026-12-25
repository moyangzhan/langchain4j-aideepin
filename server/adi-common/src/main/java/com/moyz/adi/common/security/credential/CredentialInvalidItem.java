package com.moyz.adi.common.security.credential;

import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.NoArgsConstructor;

/**
 * One surface whose stored credential fails to decrypt,
 * named by type and its admin-visible name (platform name or config key).
 */
@Data
@NoArgsConstructor
@AllArgsConstructor
public class CredentialInvalidItem {
    private String type;
    private String name;
}
