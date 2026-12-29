package com.moyz.adi.common.security.acl;

import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.LocalCache;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ObjectNode;

import java.util.List;

import static com.moyz.adi.common.cosntant.AdiConstant.SysConfigKey.MODEL_OUTPUT_URL_ACL;

/**
 * The egress policy of the model output URL fetch.
 * It binds {@link EgressAcl} to the http and https protocols.
 * The policy is stored in the sys-config key {@code model_output_url_acl}.
 * See the base class for the decision order and the acl_ config keys.
 */
@Slf4j
public class ModelOutputUrlAcl extends EgressAcl {

    public static final List<String> SUPPORTED_PROTOCOLS = List.of("http", "https");

    private ModelOutputUrlAcl(ObjectNode config) {
        super(config, SUPPORTED_PROTOCOLS);
    }

    /**
     * Parses the policy from the sys-config value.
     * A missing or invalid value falls back to the default policy.
     */
    public static ModelOutputUrlAcl fromConfig(String configValue) {
        if (StringUtils.isBlank(configValue)) {
            log.warn("{} is missing in sys config, defaults applied", MODEL_OUTPUT_URL_ACL);
            return defaults();
        }
        try {
            return new ModelOutputUrlAcl(toObjectNode(configValue));
        } catch (IllegalArgumentException e) {
            log.warn("Invalid acl config of the model output URL fetch, defaults applied: {}",
                    e.getMessage());
            return defaults();
        }
    }

    /**
     * Reads the policy from the cached sys-config value.
     * A missing or invalid value falls back to the default policy.
     */
    public static ModelOutputUrlAcl fromCache() {
        return fromConfig(LocalCache.CONFIGS.get(MODEL_OUTPUT_URL_ACL));
    }

    /**
     * Validates the sys-config value and returns the normalized JSON to persist.
     *
     * @throws BaseException A_MODEL_OUTPUT_URL_ACL_INVALID when the value is malformed,
     *                       or any acl_ key is invalid
     */
    public static String normalizeForSave(String configValue) {
        ObjectNode config;
        try {
            config = StringUtils.isBlank(configValue) ? null : toObjectNode(configValue);
            new ModelOutputUrlAcl(config);
        } catch (IllegalArgumentException e) {
            throw new BaseException(ErrorEnum.A_MODEL_OUTPUT_URL_ACL_INVALID, e.getMessage());
        }
        return EgressAcl.normalizeForSave(config, SUPPORTED_PROTOCOLS).toString();
    }

    /**
     * The default policy as JSON, the shape seeded on startup and on a fresh install.
     */
    public static String defaultsJson() {
        return EgressAcl.withDefaults(null, SUPPORTED_PROTOCOLS).toString();
    }

    public static ModelOutputUrlAcl defaults() {
        return new ModelOutputUrlAcl(null);
    }

    private static ObjectNode toObjectNode(String configValue) {
        JsonNode parsed = JsonUtil.toJsonNode(configValue);
        if (null == parsed || !parsed.isObject()) {
            throw new IllegalArgumentException("config must be a JSON object");
        }
        return (ObjectNode) parsed;
    }
}
