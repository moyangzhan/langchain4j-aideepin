package com.moyz.adi.common.filter;

import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.cosntant.RedisKeyConstant;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.enums.UserStatusEnum;
import com.moyz.adi.common.util.JsonUtil;
import jakarta.servlet.http.HttpServletResponse;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.core.annotation.Order;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.ValueOperations;
import org.springframework.mock.web.MockFilterChain;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.test.util.ReflectionTestUtils;

import java.text.MessageFormat;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * 鉴权白名单与管理端限制按应用内路径（请求 URI 去掉容器上下文路径）判定，根部署与子路径部署结论一致；
 * 外部 API 请求只凭 ExtApiAuthFilter 留下的上下文标记放行，不按路径放行。
 */
class TokenFilterTest {

    private TokenFilter filter;
    private ValueOperations<String, String> values;

    @BeforeEach
    @SuppressWarnings("unchecked")
    void setup() {
        filter = new TokenFilter();
        StringRedisTemplate redis = mock(StringRedisTemplate.class);
        values = mock(ValueOperations.class);
        when(redis.opsForValue()).thenReturn(values);
        ReflectionTestUtils.setField(filter, "stringRedisTemplate", redis);
    }

    @AfterEach
    void cleanup() {
        ThreadContext.unload();
    }

    @Test
    void extApiPathIsNotPassedByPathAlone() throws Exception {
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, run("", "/ext/v1/character/chat", null));
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, run("", "/ext/v1/character/chat", "ext-some-key"));
    }

    @Test
    void extApiRequestPassesOnUpstreamContextAndKeepsIt() throws Exception {
        User owner = new User();
        owner.setId(7L);
        ThreadContext.setCurrentUser(owner);
        ThreadContext.setExtApiContext(true, "entity-uuid", "character");
        assertEquals(HttpServletResponse.SC_OK, run("", "/ext/v1/character/chat", "ext-some-key"));
        assertTrue(ThreadContext.isExtApiRequest());
        assertEquals(7L, ThreadContext.getCurrentUser().getId());
    }

    @Test
    void extApiFilterIsOrderedBeforeTokenFilter() {
        assertTrue(ExtApiAuthFilter.class.getAnnotation(Order.class).value()
                < TokenFilter.class.getAnnotation(Order.class).value());
    }

    @Test
    void whitelistedPathPassesUnderRootAndSubContext() throws Exception {
        assertEquals(HttpServletResponse.SC_OK, run("", "/auth/login", null));
        assertEquals(HttpServletResponse.SC_OK, run("/api", "/api/auth/login", null));
        assertEquals(HttpServletResponse.SC_OK, run("/api", "/api/assets/app.js", null));
    }

    @Test
    void protectedPathWithoutTokenIsRejected() throws Exception {
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, run("", "/user/info", null));
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, run("/api", "/api/user/info", null));
    }

    @Test
    void slashSuffixedEntriesMatchSubtreesOnly() throws Exception {
        assertEquals(HttpServletResponse.SC_OK, run("", "/mcp/public/list", null));
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, run("", "/mcp/publicx", null));
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, run("", "/mcp/publicX/list", null));
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, run("", "/mcp/public", null));
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, run("", "/authorize/login", null));
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, run("", "/models/list", null));
    }

    @Test
    void everyWhitelistEntryIsSubtreeStyled() {
        for (String entry : TokenFilter.EXCLUDE_API) {
            assertTrue(entry.endsWith("/"), entry);
        }
        for (String entry : TokenFilter.TOKEN_IN_PARAMS) {
            assertTrue(entry.endsWith("/"), entry);
        }
    }

    @Test
    void queryTokenAppliesBelowResourcePrefixesOnly() throws Exception {
        stubUser("qt-token", false);
        assertEquals(HttpServletResponse.SC_OK, runWithQueryToken("/image/abc.png", "qt-token"));
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, runWithQueryToken("/image", "qt-token"));
    }

    @Test
    void frozenSnapshotIsRejectedOnProtectedPaths() throws Exception {
        stubUser("frozen-token", false, UserStatusEnum.FREEZE);
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, run("", "/user/config", "frozen-token"));
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, run("", "/character/chat/process", "frozen-token"));
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, run("", "/admin/user/search", "frozen-token"));
        assertEquals(HttpServletResponse.SC_UNAUTHORIZED, runWithQueryToken("/image/abc.png", "frozen-token"));
    }

    @Test
    void frozenSnapshotIsAnonymousOnPublicPaths() throws Exception {
        stubUser("frozen-token", false, UserStatusEnum.FREEZE);
        java.util.concurrent.atomic.AtomicReference<User> inChain = new java.util.concurrent.atomic.AtomicReference<>();
        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/auth/login");
        request.addHeader("Authorization", "frozen-token");
        MockHttpServletResponse response = new MockHttpServletResponse();
        filter.doFilter(request, response, (req, res) -> inChain.set(ThreadContext.getCurrentUser()));
        assertEquals(HttpServletResponse.SC_OK, response.getStatus());
        assertNull(inChain.get());
    }

    @Test
    void normalSnapshotStillAuthenticates() throws Exception {
        stubUser("ok-token", false, UserStatusEnum.NORMAL);
        assertEquals(HttpServletResponse.SC_OK, run("", "/user/config", "ok-token"));
    }

    @Test
    void snapshotWithoutStatusStillAuthenticatesButLeavesATrace() throws Exception {
        stubUser("no-status-token", false, null);
        java.util.concurrent.atomic.AtomicReference<User> inChain = new java.util.concurrent.atomic.AtomicReference<>();
        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/user/config");
        request.addHeader("Authorization", "no-status-token");
        MockHttpServletResponse response = new MockHttpServletResponse();
        filter.doFilter(request, response, (req, res) -> inChain.set(ThreadContext.getCurrentUser()));
        assertEquals(HttpServletResponse.SC_OK, response.getStatus());
        assertNotNull(inChain.get());
    }

    private void stubUser(String token, boolean admin) {
        stubUser(token, admin, null);
    }

    private void stubUser(String token, boolean admin, UserStatusEnum status) {
        User user = new User();
        user.setId(1L);
        user.setIsAdmin(admin);
        user.setUserStatus(status);
        when(values.get(MessageFormat.format(RedisKeyConstant.USER_TOKEN, token))).thenReturn(JsonUtil.toJson(user));
    }

    private int run(String contextPath, String uri, String token) throws Exception {
        MockHttpServletRequest request = new MockHttpServletRequest("GET", uri);
        request.setContextPath(contextPath);
        if (token != null) {
            request.addHeader("Authorization", token);
        }
        MockHttpServletResponse response = new MockHttpServletResponse();
        filter.doFilter(request, response, new MockFilterChain());
        return response.getStatus();
    }

    private int runWithQueryToken(String uri, String token) throws Exception {
        MockHttpServletRequest request = new MockHttpServletRequest("GET", uri);
        request.setContextPath("");
        request.addParameter("token", token);
        MockHttpServletResponse response = new MockHttpServletResponse();
        filter.doFilter(request, response, new MockFilterChain());
        return response.getStatus();
    }
}
