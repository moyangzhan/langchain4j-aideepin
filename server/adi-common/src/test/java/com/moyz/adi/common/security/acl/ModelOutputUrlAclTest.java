package com.moyz.adi.common.security.acl;

import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.enums.SysLogScene;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.SpringUtil;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.MessageSource;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.context.support.StaticMessageSource;
import org.springframework.test.util.ReflectionTestUtils;

import java.io.IOException;
import java.net.URI;
import java.util.Locale;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Covers the sys-config policy of the model output URL fetch.
 * A missing, malformed or invalid value falls back to the default policy.
 * A valid value applies its deny rules.
 * Saving normalizes the JSON or rejects it with A0090.
 * The sys-config key maps to its dedicated log scene.
 */
class ModelOutputUrlAclTest {

    private static final String DEFAULTS_JSON = "{\"acl_request_scope\":\"public\","
            + "\"acl_allow_protocols\":[\"http\",\"https\"],\"acl_allow_hosts\":[],"
            + "\"acl_allow_ports\":[],\"acl_deny_hosts\":[],\"acl_deny_ports\":[]}";

    private GenericApplicationContext context;

    @BeforeEach
    void setup() {
        StaticMessageSource messages = new StaticMessageSource();
        messages.setUseCodeAsDefaultMessage(true);
        define(messages, "A_REMOTE_FETCH_BLOCKED", "fetch {0} blocked: {1}");
        define(messages, "A_MODEL_OUTPUT_URL_ACL_INVALID", "invalid policy: {0}");
        define(messages, "A_WF_EGRESS_DENIAL_PROTOCOL", "protocol {0}");
        define(messages, "A_WF_EGRESS_DENIAL_PORT", "port {0}");
        define(messages, "A_WF_EGRESS_DENIAL_HOST", "host denied");
        define(messages, "A_WF_EGRESS_DENIAL_NOT_ALLOWED", "not on the allow list");
        define(messages, "A_WF_EGRESS_DENIAL_NON_PUBLIC_IP", "non-public {0}");
        define(messages, "A_WF_EGRESS_DENIAL_PUBLIC_IP", "public {0}");
        context = new GenericApplicationContext();
        context.registerBean("messageSource", MessageSource.class, () -> messages);
        context.refresh();
        new SpringUtil().setApplicationContext(context);
    }

    @AfterEach
    void cleanup() {
        context.close();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void missingMalformedOrInvalidValuesFallBackToTheDefaultPolicy() {
        for (String value : new String[]{null, "", "   ", "not json", "[]",
                "{\"acl_request_scope\":\"bogus\"}"}) {
            ModelOutputUrlAcl acl = ModelOutputUrlAcl.fromConfig(value);

            assertNull(acl.checkWithoutDns("https", "8.8.8.8", 443));
            assertEquals(EgressAclDenial.NON_PUBLIC_IP,
                    acl.checkWithoutDns("https", "10.0.0.5", 443).kind());
            assertEquals(EgressAclDenial.PROTOCOL,
                    acl.checkWithoutDns("ftp", "ftp.example.com", 21).kind());
        }
    }

    @Test
    void aConfiguredDenyRuleDeniesALiteralHostInTheFetcher() throws IOException {
        ModelOutputUrlAcl acl = ModelOutputUrlAcl.fromConfig(
                "{\"acl_request_scope\":\"all\",\"acl_deny_hosts\":[\"10.0.0.5\"]}");

        assertNull(acl.checkWithoutDns("https", "8.8.8.8", 443));
        BaseException error = assertThrows(BaseException.class,
                () -> EgressUrlFetcher.checkHop(URI.create("http://10.0.0.5/a.png"), acl));
        assertEquals(ErrorEnum.A_REMOTE_FETCH_BLOCKED.getCode(), error.getCode());
        assertTrue(error.getMessage().contains("host denied"), error.getMessage());
    }

    @Test
    void savingNormalizesTheValueIntoTheCompleteAclKeys() {
        assertEquals(DEFAULTS_JSON, ModelOutputUrlAcl.normalizeForSave(null));
        assertEquals(DEFAULTS_JSON, ModelOutputUrlAcl.normalizeForSave(""));

        String normalized =
                ModelOutputUrlAcl.normalizeForSave("{\"acl_request_scope\":\"PUBLIC\"}");

        assertEquals(DEFAULTS_JSON, normalized);
    }

    @Test
    void savingKeepsConfiguredRulesWhileFillingMissingKeys() {
        String normalized = ModelOutputUrlAcl.normalizeForSave(
                "{\"acl_request_scope\":\"all\",\"acl_deny_hosts\":[\"10.0.0.5\"]}");

        assertEquals("{\"acl_request_scope\":\"all\",\"acl_allow_protocols\":[\"http\",\"https\"],"
                + "\"acl_allow_hosts\":[],\"acl_allow_ports\":[],"
                + "\"acl_deny_hosts\":[\"10.0.0.5\"],\"acl_deny_ports\":[]}", normalized);
    }

    @Test
    void invalidValuesAreRejectedWithA0090WhenSaved() {
        for (String invalid : new String[]{"not json", "[]", "{\"acl_request_scope\":\"bogus\"}",
                "{\"acl_allow_ports\":[8080]}", "{\"acl_allow_hosts\":[\"*.example.com\"]}",
                "{\"acl_deny_ports\":[0]}"}) {
            BaseException error = assertThrows(BaseException.class,
                    () -> ModelOutputUrlAcl.normalizeForSave(invalid));

            assertEquals(ErrorEnum.A_MODEL_OUTPUT_URL_ACL_INVALID.getCode(), error.getCode());
            assertTrue(error.getMessage().startsWith("A0090: invalid policy: "),
                    error.getMessage());
        }
    }

    @Test
    void defaultsJsonMatchesTheSeededShape() {
        assertEquals(DEFAULTS_JSON, ModelOutputUrlAcl.defaultsJson());
    }

    @Test
    void theSysConfigKeyMapsToItsDedicatedLogScene() {
        assertEquals(SysLogScene.MODEL_OUTPUT_URL_ACL,
                SysLogScene.getBySysConfigKey("model_output_url_acl"));
    }

    private static void define(StaticMessageSource messages, String key, String pattern) {
        messages.addMessage(key, Locale.ROOT, pattern);
        messages.addMessage(key, Locale.getDefault(), pattern);
    }
}
