package com.moyz.adi.common.workflow.node.mailsender;

import com.moyz.adi.common.security.acl.EgressAcl;
import lombok.extern.slf4j.Slf4j;
import tools.jackson.databind.node.ObjectNode;

import java.util.List;

/**
 * The egress policy of the mail send component: {@link EgressAcl} bound to the smtps protocol.
 * See the base class for the decision order and the acl_ config keys.
 */
@Slf4j
public class MailTargetAcl extends EgressAcl {

    public static final List<String> SUPPORTED_PROTOCOLS = List.of("smtps");

    public static final String SMTPS = "smtps";

    private MailTargetAcl(ObjectNode config) {
        super(config, SUPPORTED_PROTOCOLS);
    }

    /**
     * Parses the policy from the component config; if any acl_ key is invalid, the whole config
     * falls back to the default policy and a warning is logged.
     */
    public static MailTargetAcl fromConfig(ObjectNode config) {
        try {
            return new MailTargetAcl(config);
        } catch (IllegalArgumentException e) {
            log.warn("Invalid acl config of the mail send component, defaults applied: {}", e.getMessage());
            return defaults();
        }
    }

    public static MailTargetAcl defaults() {
        return new MailTargetAcl(null);
    }

    public static ObjectNode normalizeForSave(ObjectNode componentConfig) {
        return EgressAcl.normalizeForSave(componentConfig, SUPPORTED_PROTOCOLS);
    }

    public static ObjectNode withDefaults(ObjectNode componentConfig) {
        return EgressAcl.withDefaults(componentConfig, SUPPORTED_PROTOCOLS);
    }
}
