package com.moyz.adi.common.workflow;

import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.workflow.node.httprequest.HttpRequestAcl;
import com.moyz.adi.common.workflow.node.mailsender.MailTargetAcl;
import org.junit.jupiter.api.Test;
import tools.jackson.databind.node.ObjectNode;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

/**
 * 组件配置的读写：带出站策略的组件（HTTP 请求、邮件发送）的 acl_ 键被校验与补齐，其他组件原样保留。
 * <p>
 * Reading and writing component configs: the acl_ keys of components with an egress policy (HTTP
 * request, mail send) are validated and completed, while any other component passes through
 * untouched.
 * </p>
 */
class WfComponentConfigsTest {

    private static final String HTTP_REQUEST = WfComponentNameEnum.HTTP_REQUEST.getName();

    private static final String MAIL_SEND = WfComponentNameEnum.MAIL_SEND.getName();

    @Test
    void httpRequestConfigGoesThroughTheAccessControl() {
        ObjectNode submitted = json("{\"acl_allow_hosts\":[\"NAS.local\"],\"timeout\":30}");

        assertEquals(HttpRequestAcl.normalizeForSave(submitted),
                WfComponentConfigs.normalizeForSave(HTTP_REQUEST, submitted));
        assertEquals(HttpRequestAcl.withDefaults(submitted),
                WfComponentConfigs.withDefaults(HTTP_REQUEST, submitted));
    }

    @Test
    void mailSendConfigGoesThroughTheAccessControl() {
        ObjectNode submitted = json("{\"acl_allow_hosts\":[\"NAS.local\"],\"timeout\":30}");

        assertEquals(MailTargetAcl.normalizeForSave(submitted),
                WfComponentConfigs.normalizeForSave(MAIL_SEND, submitted));
        assertEquals(MailTargetAcl.withDefaults(submitted),
                WfComponentConfigs.withDefaults(MAIL_SEND, submitted));
    }

    @Test
    void otherComponentsKeepTheirConfigAsSubmitted() {
        String answer = WfComponentNameEnum.LLM_ANSWER.getName();
        ObjectNode arbitrary = json("{\"acl_mode\":\"whatever\",\"foo\":\"bar\"}");

        assertSame(arbitrary, WfComponentConfigs.normalizeForSave(answer, arbitrary));
        assertSame(arbitrary, WfComponentConfigs.withDefaults(answer, arbitrary));
        assertEquals(json("{}"), WfComponentConfigs.normalizeForSave(answer, null));
        assertNull(WfComponentConfigs.withDefaults(answer, null));
    }

    @Test
    void unknownComponentNamesAreNotTouched() {
        ObjectNode arbitrary = json("{\"acl_request_scope\":\"private\"}");

        assertSame(arbitrary, WfComponentConfigs.normalizeForSave("Retired", arbitrary));
        assertSame(arbitrary, WfComponentConfigs.withDefaults("Retired", arbitrary));
        assertEquals(json("{}"), WfComponentConfigs.normalizeForSave("Retired", null));
        assertNull(WfComponentConfigs.withDefaults("Retired", null));
    }

    private static ObjectNode json(String text) {
        return (ObjectNode) JsonUtil.toJsonNode(text);
    }
}
