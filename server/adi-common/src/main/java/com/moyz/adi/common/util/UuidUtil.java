package com.moyz.adi.common.util;

import java.security.SecureRandom;
import java.util.HexFormat;
import java.util.UUID;

public class UuidUtil {

    private static final SecureRandom RANDOM = new SecureRandom();

    private static long lastTs = Long.MIN_VALUE;

    private static int counter;

    private UuidUtil() {
    }

    /**
     * Generate a UUID v7 (RFC 9562) as a 32-character string without dashes.
     * The value is strictly monotonic within the process and unique across processes.
     * Use {@link #createToken()} for credentials.
     */
    public static synchronized String createShort() {
        long ts = System.currentTimeMillis();
        if (ts > lastTs) {
            lastTs = ts;
            counter = RANDOM.nextInt(0x1000);
        } else if (counter < 0xFFF) {
            counter++;
        } else {
            lastTs = lastTs + 1;
            counter = RANDOM.nextInt(0x1000);
        }
        long msb = (lastTs & 0xFFFFFFFFFFFFL) << 16 | 0x7000L | counter;
        byte[] r = new byte[8];
        RANDOM.nextBytes(r);
        long randB = 0L;
        for (int i = 0; i < 8; i++) {
            randB = randB << 8 | (r[i] & 0xFFL);
        }
        long lsb = randB & 0x3FFFFFFFFFFFFFFFL | 0x8000000000000000L;
        return new UUID(msb, lsb).toString().replace("-", "");
    }

    /**
     * Generate a 32-character hexadecimal random token with 128 bits of full random entropy.
     * The token carries no timestamp and no ordering.
     * Intended for credentials such as session tokens, activation codes and password-reset codes.
     */
    public static String createToken() {
        byte[] bytes = new byte[16];
        RANDOM.nextBytes(bytes);
        return HexFormat.of().formatHex(bytes);
    }

    /**
     * Convert a 32-char uuid without dashes into its 36-char dashed form.
     * The input must be 32 hex chars. A 36-char input is returned as-is.
     */
    public static String toCanonical(String shortUuid) {
        String s = shortUuid.replace("-", "");
        return s.substring(0, 8) + '-' +
               s.substring(8, 12) + '-' +
               s.substring(12, 16) + '-' +
               s.substring(16, 20) + '-' +
               s.substring(20, 32);
    }

    /**
     * Convert a canonical 36-char uuid into its 32-char form without dashes.
     */
    public static String toShort(String canonicalUuid) {
        return canonicalUuid.replace("-", "");
    }
}
