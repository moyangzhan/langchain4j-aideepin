package com.moyz.adi.common.workflow;

import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.workflow.node.httprequest.HttpRequestAcl;
import com.moyz.adi.common.workflow.node.mailsender.MailTargetAcl;
import tools.jackson.databind.node.ObjectNode;

/**
 * 组件配置的读写规则：保存时校验并补齐默认值，读取时补齐缺失的默认值。
 * <p>
 * Rules for reading and writing component configs: validated and completed with defaults on save,
 * and missing defaults filled in on read.
 * </p>
 */
public final class WfComponentConfigs {

    private WfComponentConfigs() {
    }

    /**
     * 保存时的配置规范化：带出站策略的组件校验并补齐 acl_ 键，其他组件原样保留，null 记为 {}。
     * <p>
     * Normalizes a config on save: the acl_ keys of components with an egress policy are
     * validated and completed with defaults, any other component is stored as submitted, and
     * null is stored as {}.
     * </p>
     *
     * @throws BaseException A_WF_COMPONENT_CONFIG_INVALID 任一 acl_ 键不合法 / when any acl_ key is invalid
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
     * 展示用的配置：带出站策略的组件补齐缺失的 acl_ 默认值，其他组件原样返回。
     * <p>
     * Returns the config for display: missing acl_ defaults are filled in for components with an
     * egress policy, and any other component is returned unchanged.
     * </p>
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
