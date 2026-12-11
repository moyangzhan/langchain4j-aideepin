package com.moyz.adi.common.workflow;

import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.workflow.node.httprequest.HttpRequestAcl;
import org.junit.jupiter.api.Test;
import tools.jackson.databind.node.ObjectNode;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

/**
 * 组件配置的读写：HTTP 请求组件的 acl_ 键被校验与补齐，其他组件原样保留。
 * <p>
 * Reading and writing component configs: the acl_ keys of the HTTP request component are validated
 * and completed, while any other component passes through untouched.
 * </p>
 */
class WfComponentConfigsTest {

    private static final String HTTP_REQUEST = WfComponentNameEnum.HTTP_REQUEST.getName();

    @Test
    void httpRequestConfigGoesThroughTheAccessControl() {
        ObjectNode submitted = json("{\"acl_allow_hosts\":[\"NAS.local\"],\"timeout\":30}");

        assertEquals(HttpRequestAcl.normalizeForSave(submitted),
                WfComponentConfigs.normalizeForSave(HTTP_REQUEST, submitted));
        assertEquals(HttpRequestAcl.withDefaults(submitted),
                WfComponentConfigs.withDefaults(HTTP_REQUEST, submitted));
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
