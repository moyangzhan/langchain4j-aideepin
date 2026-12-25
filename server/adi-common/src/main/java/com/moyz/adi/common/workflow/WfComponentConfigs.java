package com.moyz.adi.common.workflow;

import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.workflow.node.httprequest.HttpRequestAcl;
import com.moyz.adi.common.workflow.node.mailsender.MailTargetAcl;
import tools.jackson.databind.node.ObjectNode;

/**
 * Rules for reading and writing component configs: validated and completed with defaults on save,
 * and missing defaults filled in on read.
 */
public final class WfComponentConfigs {

    private WfComponentConfigs() {
    }

    /**
     * Normalizes a config on save: the acl_ keys of components with an egress policy are
     * validated and completed with defaults, any other component is stored as submitted, and
     * null is stored as {}.
     *
     * @throws BaseException A_WF_COMPONENT_CONFIG_INVALID when any acl_ key is invalid
     */
    public static ObjectNode normalizeForSave(String componentName, ObjectNode componentConfig) {
        WfComponentNameEnum name = WfComponentNameEnum.getByName(componentName);
        if (WfComponentNameEnum.HTTP_REQUEST == name) {
            return HttpRequestAcl.normalizeForSave(componentConfig);
        }
        if (WfComponentNameEnum.MAIL_SEND == name) {
            return MailTargetAcl.normalizeForSave(componentConfig);
        }
        return null == componentConfig ? JsonUtil.createObjectNode() : componentConfig;
    }

    /**
     * Returns the config for display: missing acl_ defaults are filled in for components with an
     * egress policy, and any other component is returned unchanged.
     */
    public static ObjectNode withDefaults(String componentName, ObjectNode componentConfig) {
        WfComponentNameEnum name = WfComponentNameEnum.getByName(componentName);
        if (WfComponentNameEnum.HTTP_REQUEST == name) {
            return HttpRequestAcl.withDefaults(componentConfig);
        }
        if (WfComponentNameEnum.MAIL_SEND == name) {
            return MailTargetAcl.withDefaults(componentConfig);
        }
        return componentConfig;
    }
}
