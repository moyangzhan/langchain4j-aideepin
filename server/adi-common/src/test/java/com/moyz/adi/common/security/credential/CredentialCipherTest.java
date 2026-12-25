package com.moyz.adi.common.security.credential;

import com.baomidou.mybatisplus.core.exceptions.MybatisPlusException;
import com.moyz.adi.common.util.AesUtil;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * The enc:v1: contract: blank values pass through,
 * and a prefixed value is decrypted after stripping the prefix.
 * Unprefixed values route by surface:
 * decrypt serves surfaces whose stored values are ciphertext (the mail node password);
 * it tries them as legacy bare ciphertext first and returns them as-is on failure.
 * decryptIfPrefixed serves surfaces where unprefixed values are plaintext by definition:
 * platform keys and sys_config rows, decrypting only prefix-carrying values.
 * A wrong key still fails loudly for prefixed values.
 */
class CredentialCipherTest {

    private static final String AES_KEY = "0123456789abcdef";
    private String previousAesKey;

    @BeforeEach
    void setUp() {
        previousAesKey = AesUtil.AES_KEY;
        AesUtil.AES_KEY = AES_KEY;
    }

    @AfterEach
    void tearDown() {
        AesUtil.AES_KEY = previousAesKey;
    }

    @Test
    void encryptedValueDecryptsBackToThePlaintext() {
        String encrypted = CredentialCipher.encryptIfNeeded("sk-secret-key");

        assertTrue(encrypted.startsWith(CredentialCipher.PREFIX));
        assertEquals("sk-secret-key", CredentialCipher.decrypt(encrypted));
        assertEquals("sk-secret-key", CredentialCipher.decryptIfPrefixed(encrypted));
    }

    @Test
    void blankValuesPassThroughUnchanged() {
        assertNull(CredentialCipher.encryptIfNeeded(null));
        assertEquals(" ", CredentialCipher.encryptIfNeeded(" "));
        assertNull(CredentialCipher.decrypt(null));
        assertNull(CredentialCipher.decryptIfPrefixed(null));
    }

    @Test
    void bareLegacyCiphertextIsDecryptedAsVersionZero() {
        assertEquals("sk-secret-key", CredentialCipher.decrypt(AesUtil.encrypt("sk-secret-key")));
    }

    @Test
    void barePlaintextPassesThroughOnCiphertextSurfacesToo() {
        assertEquals("plain-pass", CredentialCipher.decrypt("plain-pass"));
    }

    @Test
    void bareValueIsPlaintextOnPrefixOnlySurfaces() {
        assertEquals("sk-plain", CredentialCipher.decryptIfPrefixed("sk-plain"));
        assertEquals(AesUtil.encrypt("sk-secret"), CredentialCipher.decryptIfPrefixed(AesUtil.encrypt("sk-secret")));
    }

    @Test
    void alreadyEncryptedValueIsNotEncryptedTwice() {
        String encrypted = CredentialCipher.encryptIfNeeded("sk-secret-key");

        assertEquals(encrypted, CredentialCipher.encryptIfNeeded(encrypted));
    }

    @Test
    void futureVersionPrefixIsNotEncryptedAgain() {
        assertEquals("enc:v2:opaque", CredentialCipher.encryptIfNeeded("enc:v2:opaque"));
    }

    @Test
    void futureVersionTakesTheLegacyRouteUntilItsCaseExists() {
        assertEquals("enc:v2:opaque", CredentialCipher.decrypt("enc:v2:opaque"));
        assertEquals("enc:v2:opaque", CredentialCipher.decryptIfPrefixed("enc:v2:opaque"));
    }

    @Test
    void v1ValueWithAColonInTheBodyStillDecrypts() {
        String encrypted = CredentialCipher.encryptIfNeeded("sk:secret:key");

        assertEquals("sk:secret:key", CredentialCipher.decrypt(encrypted));
    }

    @Test
    void decryptionWithTheWrongKeyFailsLoudly() {
        String encrypted = CredentialCipher.encryptIfNeeded("sk-secret-key");
        AesUtil.AES_KEY = "fedcba9876543210";

        assertThrows(MybatisPlusException.class, () -> CredentialCipher.decrypt(encrypted));
        assertThrows(MybatisPlusException.class, () -> CredentialCipher.decryptIfPrefixed(encrypted));
    }
}
