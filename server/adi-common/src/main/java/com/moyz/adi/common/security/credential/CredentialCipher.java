package com.moyz.adi.common.security.credential;

import com.moyz.adi.common.util.AesUtil;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;

import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Prefix-aware encryption for credentials stored in database columns,
 * and the decryption routes for every surface it manages.
 * <p>
 * 1. Blank values pass through unchanged, so "is the key configured" checks keep working;
 * 2. values shaped like {@code enc:vN:...} are decrypted by the version branch for N in
 *    {@link #decrypt}; version 1 is the current write format;
 * 3. unprefixed values mean different things per surface, so there are two routes:
 *    {@link #decrypt} serves surfaces whose stored values are ciphertext — the workflow
 *    mail node password is encrypted on save, so an unprefixed value is legacy bare
 *    ciphertext (version 0) and is tried with the legacy decryption;
 *    when that fails, the value is returned as-is
 *    (it is plaintext, e.g. saved while the component was disabled);
 *    {@link #decryptIfPrefixed} serves surfaces where unprefixed values are plaintext
 *    by definition — platform keys and sys_config rows were never encrypted before
 *    this convention — and only decrypts values carrying a version prefix.
 * <p>
 * Saving always produces a version 1 value.
 * Future versions (enc:v2 and beyond) add a switch case in {@link #decrypt};
 * the default branch is the legacy version-0 route, so a new case must come before it.
 * {@link #encryptIfNeeded} and {@link #decryptIfPrefixed} match any {@code enc:vN:}
 * prefix, so they need no per-version change.
 * Applies to data saved through the service layer.
 */
@Slf4j
public class CredentialCipher {

    public static final String PREFIX = "enc:v1:";

    private static final String VERSION_V1 = "v1";

    private static final Pattern VERSIONED_VALUE = Pattern.compile("^enc:(v\\d+):(.*)$", Pattern.DOTALL);

    public static String encryptIfNeeded(String plain) {
        if (StringUtils.isBlank(plain) || VERSIONED_VALUE.matcher(plain).matches()) {
            return plain;
        }
        return PREFIX + AesUtil.encrypt(plain);
    }

    /**
     * Full decryption route: a value carrying an {@code enc:vN:} prefix goes to the
     * branch for that version; unprefixed values (and unknown versions) use the legacy
     * version-0 route, which falls back to the value as plaintext when decryption fails.
     */
    public static String decrypt(String value) {
        if (StringUtils.isBlank(value)) {
            return value;
        }
        Matcher matcher = VERSIONED_VALUE.matcher(value);
        if (!matcher.matches()) {
            return decryptV0OrPlaintext(value);
        }
        String body = matcher.group(2);
        return switch (matcher.group(1)) {
            case VERSION_V1 -> decryptV1(body);
            default -> decryptV0OrPlaintext(value);
        };
    }

    /**
     * Decrypts only values carrying an {@code enc:vN:} prefix;
     * unprefixed values are plaintext by definition.
     */
    public static String decryptIfPrefixed(String value) {
        if (StringUtils.isBlank(value) || !VERSIONED_VALUE.matcher(value).matches()) {
            return value;
        }
        return decrypt(value);
    }

    private static String decryptV1(String body) {
        try {
            return AesUtil.decrypt(body);
        } catch (RuntimeException e) {
            CredentialChangeMonitor.notifyDecryptFailure();
            throw e;
        }
    }

    private static String decryptV0OrPlaintext(String value) {
        try {
            return AesUtil.decrypt(value);
        } catch (Exception e) {
            log.warn("Credential value failed the version-0 decryption attempt, treat it as plaintext", e);
            return value;
        }
    }
}
