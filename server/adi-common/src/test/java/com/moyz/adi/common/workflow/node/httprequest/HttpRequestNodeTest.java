package com.moyz.adi.common.workflow.node.httprequest;

import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import com.moyz.adi.common.workflow.NodeProcessResult;
import com.moyz.adi.common.workflow.WfNodeState;
import com.moyz.adi.common.workflow.WfState;
import com.moyz.adi.common.workflow.data.NodeIOData;
import com.sun.net.httpserver.HttpExchange;
import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.MessageSource;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.context.support.StaticMessageSource;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.validation.beanvalidation.LocalValidatorFactoryBean;
import tools.jackson.databind.node.ObjectNode;

import java.io.IOException;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.ServerSocket;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * HTTP 请求节点对真实回环服务的访问控制：默认策略拦住各种写法的回环地址且不发出请求，放行的目标能正常访问，
 * 协议、端口、拒绝列表在各层生效，重定向的下一跳同样受检，网络故障时沿用原有的静默行为。
 * <p>
 * Access control of the HTTP request node against a real loopback service: the default policy
 * stops loopback addresses however they are spelled, without sending a request, while allowed
 * targets are reached. The protocol, port and deny lists take effect at each layer, the next hop
 * of a redirect is checked as well, and network failures keep the previous silent behaviour.
 * </p>
 */
class HttpRequestNodeTest {

    private static final String REDIRECT_PREFIX = "/redirect/";

    private static final String OK = "/ok";

    private final Map<String, AtomicInteger> requests = new ConcurrentHashMap<>();

    private HttpServer http;

    private int port;

    private GenericApplicationContext context;

    @BeforeEach
    void setup() throws IOException {
        StaticMessageSource messages = new StaticMessageSource();
        messages.setUseCodeAsDefaultMessage(true);
        define(messages, "A_WF_HTTP_TARGET_BLOCKED", "target {0} rejected: {1}");
        define(messages, "A_WF_EGRESS_DENIAL_PROTOCOL", "protocol {0}");
        define(messages, "A_WF_EGRESS_DENIAL_PORT", "port {0}");
        define(messages, "A_WF_EGRESS_DENIAL_HOST", "host denied");
        define(messages, "A_WF_EGRESS_DENIAL_NOT_ALLOWED", "not on the allow list");
        define(messages, "A_WF_EGRESS_DENIAL_NON_PUBLIC_IP", "non-public {0}");
        define(messages, "A_WF_EGRESS_DENIAL_PUBLIC_IP", "public {0}");
        context = new GenericApplicationContext();
        context.registerBean("messageSource", MessageSource.class, () -> messages);
        context.registerBean("beanValidator", LocalValidatorFactoryBean.class, LocalValidatorFactoryBean::new);
        context.refresh();
        new SpringUtil().setApplicationContext(context);

        http = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        http.createContext("/", this::handle);
        http.start();
        port = http.getAddress().getPort();
    }

    @AfterEach
    void cleanup() {
        http.stop(0);
        context.close();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @ParameterizedTest
    @ValueSource(strings = {"127.0.0.1", "localhost", "localhost.", "127.1", "2130706433", "[::1]"})
    void defaultPolicyBlocksLoopbackHoweverItIsSpelled(String host) {
        BaseException error = blocked("{}", "http://" + host + ":" + port + OK);

        assertEquals(ErrorEnum.A_WF_HTTP_TARGET_BLOCKED.getCode(), error.getCode());
        assertTrue(error.getMessage().startsWith(ErrorEnum.A_WF_HTTP_TARGET_BLOCKED.getCode() + ": target http://" + host
                + ":" + port + " rejected: non-public "), error.getMessage());
        assertTrue(requests.isEmpty(), requests.toString());
    }

    @Test
    void blockedMessageNamesTheTargetWithoutUserInfo() {
        BaseException error = blocked("{}", "http://alice:secret@127.0.0.1:" + port + OK);

        assertEquals(blockedMessage("http://127.0.0.1:" + port, "non-public 127.0.0.1"), error.getMessage());
        assertEquals(blockedMessage("http://127.0.0.1:" + port, "non-public 127.0.0.1"),
                blocked("{}", "HTTP://127.0.0.1:" + port + OK).getMessage());
        assertTrue(requests.isEmpty(), requests.toString());
    }

    @Test
    void allScopeReachesTheTarget() {
        NodeProcessResult result = node("{\"acl_request_scope\":\"all\"}", url(OK)).onProcess();

        assertEquals(List.of("INTERNAL", "200"), texts(result));
        assertEquals(1, hits(OK));
    }

    @Test
    void allowListExceptionsReachNonPublicTargets() {
        String loopback = url(OK);
        String localName = "http://localhost:" + port + OK;
        List<List<String>> cases = List.of(
                List.of("{\"acl_allow_hosts\":[\"localhost\"]}", localName),
                List.of("{\"acl_allow_hosts\":[\"127.0.0.0/8\"]}", loopback),
                List.of("{\"acl_request_scope\":\"none\",\"acl_allow_hosts\":[\"127.0.0.1\"]}", loopback));

        for (List<String> policyAndUrl : cases) {
            assertEquals(List.of("INTERNAL", "200"), texts(node(policyAndUrl.get(0), policyAndUrl.get(1)).onProcess()));
        }
        assertEquals(cases.size(), hits(OK));
    }

    @Test
    void noneScopeDeniesEveryTarget() {
        BaseException error = blocked("{\"acl_request_scope\":\"none\"}", url(OK));

        assertEquals(blockedMessage(url(""), "not on the allow list"), error.getMessage());
        assertTrue(requests.isEmpty(), requests.toString());
    }

    @Test
    void protocolPortAndDenyListsAreDecidedBeforeTheConnection() {
        assertEquals(blockedMessage(url(""), "protocol http"),
                blocked("{\"acl_allow_protocols\":[\"https\"]}", url(OK)).getMessage());
        assertEquals(blockedMessage("file://", "protocol file"), blocked("{}", "file:///etc/passwd").getMessage());
        assertEquals(blockedMessage(url(""), "port " + port),
                blocked("{\"acl_request_scope\":\"all\",\"acl_deny_ports\":[" + port + "]}", url(OK)).getMessage());
        assertEquals(blockedMessage("http://localhost:" + port, "host denied"),
                blocked("{\"acl_request_scope\":\"all\",\"acl_deny_hosts\":[\"localhost\"]}", "http://localhost:" + port + OK)
                        .getMessage());
        assertEquals(blockedMessage("http://localhost:" + port, "host denied"),
                blocked("{\"acl_request_scope\":\"all\",\"acl_deny_hosts\":[\"127.0.0.0/8\"]}", "http://localhost:" + port + OK)
                        .getMessage());
        assertTrue(requests.isEmpty(), requests.toString());
    }

    @Test
    void redirectToDeniedTargetIsNotFollowed() {
        String location = "localhost:" + port + OK;

        BaseException error = blocked("{\"acl_request_scope\":\"all\",\"acl_deny_hosts\":[\"localhost\"]}",
                url(REDIRECT_PREFIX + location));

        assertEquals(blockedMessage("http://localhost:" + port, "host denied"), error.getMessage());
        assertEquals(1, hits(REDIRECT_PREFIX + location));
        assertEquals(0, hits(OK));
    }

    @Test
    void redirectToAllowedTargetIsFollowed() {
        NodeProcessResult result = node("{\"acl_request_scope\":\"all\"}", url(REDIRECT_PREFIX + "localhost:" + port + OK))
                .onProcess();

        assertEquals(List.of("INTERNAL", "200"), texts(result));
        assertEquals(1, hits(OK));
    }

    @Test
    void redirectChainsAreFollowed() {
        NodeProcessResult result = node("{\"acl_request_scope\":\"all\"}",
                url(REDIRECT_PREFIX + "127.0.0.1:" + port + REDIRECT_PREFIX + "localhost:" + port + OK)).onProcess();

        assertEquals(List.of("INTERNAL", "200"), texts(result));
        assertEquals(1, hits(REDIRECT_PREFIX + "localhost:" + port + OK));
        assertEquals(1, hits(OK));
    }

    @Test
    void redirectedHopIsCheckedOnItsResolvedAddress() {
        String location = "127.0.0.1:" + port + OK;

        BaseException error = blocked("{\"acl_allow_hosts\":[\"localhost\"]}",
                "http://localhost:" + port + REDIRECT_PREFIX + location);

        assertEquals(blockedMessage(url(""), "non-public 127.0.0.1"), error.getMessage());
        assertEquals(1, hits(REDIRECT_PREFIX + location));
        assertEquals(0, hits(OK));
    }

    @Test
    void networkFailureKeepsItsPreviousSilentBehaviour() throws IOException {
        int closedPort;
        try (ServerSocket socket = new ServerSocket(0, 1, InetAddress.getLoopbackAddress())) {
            closedPort = socket.getLocalPort();
        }

        NodeProcessResult result = node("{\"acl_request_scope\":\"all\"}", "http://127.0.0.1:" + closedPort + OK, 10).onProcess();

        assertTrue(result.getContent().isEmpty());
    }

    @Test
    void saveTimeCheckReportsOnlyWhatTheUrlLiteralShows() {
        HttpRequestAcl lists = acl("{\"acl_deny_hosts\":[\".corp.example\"],\"acl_deny_ports\":[9999]}");
        HttpRequestAcl httpsOnly = acl("{\"acl_allow_protocols\":[\"https\"]}");

        assertEquals(new HttpRequestGuard.RefusedTarget("http://api.corp.example:8080", "host denied"),
                HttpRequestGuard.checkOnSave(lists, "http://api.corp.example:8080/path?q=1"));
        assertEquals(new HttpRequestGuard.RefusedTarget("http://corp.example", "host denied"),
                HttpRequestGuard.checkOnSave(lists, "HTTP://alice:secret@corp.example/"));
        assertEquals(new HttpRequestGuard.RefusedTarget("http://example.com:9999", "port 9999"),
                HttpRequestGuard.checkOnSave(lists, "http://example.com:9999/"));
        assertNull(HttpRequestGuard.checkOnSave(lists, "https://api.example.com/"));
        assertEquals(new HttpRequestGuard.RefusedTarget("http://api.example.com", "protocol http"),
                HttpRequestGuard.checkOnSave(httpsOnly, "http://api.example.com/"));
        assertEquals(new HttpRequestGuard.RefusedTarget("ftp://example.com", "protocol ftp"),
                HttpRequestGuard.checkOnSave(httpsOnly, "ftp://example.com/"));
        assertNull(HttpRequestGuard.checkOnSave(lists, "http://a b.example.com/"));
        assertNull(HttpRequestGuard.checkOnSave(lists, "/relative/path"));
        assertNull(HttpRequestGuard.checkOnSave(lists, ""));
        assertNull(HttpRequestGuard.checkOnSave(lists, null));
    }

    @Test
    void saveTimeCheckJudgesIpLiteralsWithoutResolving() {
        HttpRequestAcl defaults = HttpRequestAcl.fromConfig(null);
        HttpRequestAcl privateOnly = acl("{\"acl_request_scope\":\"private\"}");
        HttpRequestAcl all = acl("{\"acl_request_scope\":\"all\"}");
        HttpRequestAcl allowedLoopback = acl("{\"acl_allow_hosts\":[\"127.0.0.1\"]}");

        assertEquals("non-public 127.0.0.1",
                HttpRequestGuard.checkOnSave(defaults, "http://127.0.0.1:8080/api").reason());
        assertEquals("non-public 0:0:0:0:0:0:0:1",
                HttpRequestGuard.checkOnSave(defaults, "http://[::1]:8080/api").reason());
        assertEquals("non-public 192.168.1.10",
                HttpRequestGuard.checkOnSave(defaults, "http://192.168.1.10/").reason());
        assertEquals("public 8.8.8.8",
                HttpRequestGuard.checkOnSave(privateOnly, "http://8.8.8.8/").reason());
        assertNull(HttpRequestGuard.checkOnSave(defaults, "http://8.8.8.8/"));
        assertNull(HttpRequestGuard.checkOnSave(all, "http://127.0.0.1/"));
        assertNull(HttpRequestGuard.checkOnSave(allowedLoopback, "http://127.0.0.1/"));
        assertNull(HttpRequestGuard.checkOnSave(defaults, "http://example.com/"));
    }

    @Test
    void saveTimeCheckJudgesTheLegacyIpv4SpellingsToo() {
        HttpRequestAcl defaults = HttpRequestAcl.fromConfig(null);

        for (String url : List.of("http://127.1/", "http://10.1/", "http://192.168.1/",
                "http://2130706433/", "http://3232235777/")) {
            HttpRequestGuard.RefusedTarget refused = HttpRequestGuard.checkOnSave(defaults, url);

            assertNotNull(refused, url);
            assertTrue(refused.reason().startsWith("non-public "), url + " -> " + refused.reason());
        }
        assertNull(HttpRequestGuard.checkOnSave(defaults, "http://0177.0.0.1/"));
        assertNull(HttpRequestGuard.checkOnSave(defaults, "http://93.184.216.34/"));
    }

    private void handle(HttpExchange exchange) throws IOException {
        String path = exchange.getRequestURI().getPath();
        requests.computeIfAbsent(path, key -> new AtomicInteger()).incrementAndGet();
        if (path.startsWith(REDIRECT_PREFIX)) {
            exchange.getResponseHeaders().set("Location", "http://" + path.substring(REDIRECT_PREFIX.length()));
            exchange.sendResponseHeaders(302, -1);
        } else {
            byte[] body = "INTERNAL".getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(200, body.length);
            exchange.getResponseBody().write(body);
        }
        exchange.close();
    }

    private BaseException blocked(String config, String url) {
        return assertThrows(BaseException.class, () -> node(config, url).onProcess());
    }

    private static HttpRequestNode node(String config, String url) {
        return node(config, url, 3);
    }

    private static HttpRequestAcl acl(String config) {
        return HttpRequestAcl.fromConfig((ObjectNode) JsonUtil.toJsonNode(config));
    }

    private static HttpRequestNode node(String config, String url, int timeout) {
        WorkflowComponent component = new WorkflowComponent();
        component.setId(15L);
        component.setName("HttpRequest");
        component.setComponentConfig((ObjectNode) JsonUtil.toJsonNode(config));
        WorkflowNode node = new WorkflowNode();
        node.setId(100L);
        node.setUuid("http-node");
        node.setTitle("HTTP");
        node.setWorkflowComponentId(15L);
        node.setNodeConfig((ObjectNode) JsonUtil.toJsonNode("{\"method\":\"GET\",\"url\":\"" + url + "\",\"headers\":[],"
                + "\"params\":[],\"content_type\":\"application/json\",\"timeout\":" + timeout + ",\"retry_times\":0}"));
        return new HttpRequestNode(component, node, new WfState(new User(), List.of(), "run"), new WfNodeState());
    }

    private static List<String> texts(NodeProcessResult result) {
        return result.getContent().stream().map(NodeIOData::valueToString).toList();
    }

    private static String blockedMessage(String target, String reason) {
        return ErrorEnum.A_WF_HTTP_TARGET_BLOCKED.getCode() + ": target " + target + " rejected: " + reason;
    }

    private String url(String path) {
        return "http://127.0.0.1:" + port + path;
    }

    private int hits(String path) {
        AtomicInteger count = requests.get(path);
        return null == count ? 0 : count.get();
    }

    private static void define(StaticMessageSource messages, String key, String pattern) {
        messages.addMessage(key, Locale.ROOT, pattern);
        messages.addMessage(key, Locale.getDefault(), pattern);
    }
}
