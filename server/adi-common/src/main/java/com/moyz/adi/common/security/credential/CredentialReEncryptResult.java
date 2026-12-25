package com.moyz.adi.common.security.credential;

import lombok.Data;

/**
 * Re-encryption sweep outcome.
 * The five per-surface counts are the rows actually rewritten (also the preview scope).
 * skipped counts in-scope values that already decrypt under the active key or are plaintext;
 * failed counts in-scope values that decrypt under neither key.
 * The data stays in place either way.
 */
@Data
public class CredentialReEncryptResult {
    private int modelPlatforms;
    private int sysConfigs;
    private int mailPasswords;
    private int mcpParams;
    private int extApiKeys;
    private int skipped;
    private int failed;

    public int getTotal() {
        return modelPlatforms + sysConfigs + mailPasswords + mcpParams + extApiKeys;
    }
}
