package com.moyz.adi.common.workflow.node.httprequest;

import com.moyz.adi.common.security.acl.EgressAcl;
import lombok.extern.slf4j.Slf4j;
import tools.jackson.databind.node.ObjectNode;

import java.util.List;

/**
 * The egress policy of the HTTP request component: {@link EgressAcl} bound to the http and
 * https protocols. See the base class for the decision order and the acl_ config keys.
 */
@Slf4j
public class HttpRequestAcl extends EgressAcl {

    public static final List<String> SUPPORTED_PROTOCOLS = List.of("http", "https");

    private HttpRequestAcl(ObjectNode config) {
        super(config, SUPPORTED_PROTOCOLS);
    }

    /**
     * Parses the policy from the component config; if any acl_ key is invalid, the whole config
     * falls back to the default policy and a warning is logged.
     */
    public static HttpRequestAcl fromConfig(ObjectNode config) {
        try {
            return new HttpRequestAcl(config);
        } catch (IllegalArgumentException e) {
            log.warn("Invalid acl config of the HTTP request component, defaults applied: {}", e.getMessage());
            return defaults();
        }
    }

    public static HttpRequestAcl defaults() {
        return new HttpRequestAcl(null);
    }

    public static ObjectNode normalizeForSave(ObjectNode componentConfig) {
        return EgressAcl.normalizeForSave(componentConfig, SUPPORTED_PROTOCOLS);
    }

    public static ObjectNode withDefaults(ObjectNode componentConfig) {
        return EgressAcl.withDefaults(componentConfig, SUPPORTED_PROTOCOLS);
    }
}
