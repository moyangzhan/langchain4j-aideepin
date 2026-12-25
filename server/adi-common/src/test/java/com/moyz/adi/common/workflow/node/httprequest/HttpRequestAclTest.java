package com.moyz.adi.common.workflow.node.httprequest;

import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.security.acl.EgressAcl.Denial;
import com.moyz.adi.common.security.acl.EgressAclDenial;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.commons.lang3.StringUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.MessageSource;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.context.support.StaticMessageSource;
import org.springframework.test.util.ReflectionTestUtils;
import tools.jackson.databind.node.ObjectNode;

import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.io.Reader;
import java.net.InetAddress;
import java.net.UnknownHostException;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Properties;
import java.util.regex.Pattern;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * HTTP 请求组件访问控制的规则表：默认策略、保存时的校验与规范化、有效值补齐、请求范围与两张列表的叠加判定。
 * <p>
 * Rule table for the access control of the HTTP request component: the default policy, validation
 * and normalization on save, defaults filled in for display, and how the request scope combines
 * with the two lists.
 * </p>
 */
class HttpRequestAclTest {

    private static final String DEFAULTS = "{\"acl_request_scope\":\"public\",\"acl_allow_protocols\":[\"http\",\"https\"],"
            + "\"acl_allow_hosts\":[],\"acl_allow_ports\":[],\"acl_deny_hosts\":[],\"acl_deny_ports\":[]}";

    private static final Pattern PLACEHOLDER = Pattern.compile("\\{\\d}");

    private GenericApplicationContext context;

    @BeforeEach
    void setup() {
        StaticMessageSource messages = new StaticMessageSource();
        messages.setUseCodeAsDefaultMessage(true);
        define(messages, "A_WF_EGRESS_DENIAL_PROTOCOL", "protocol {0}");
        define(messages, "A_WF_EGRESS_DENIAL_PORT", "port {0}");
        define(messages, "A_WF_EGRESS_DENIAL_HOST", "host denied");
        define(messages, "A_WF_EGRESS_DENIAL_NOT_ALLOWED", "not on the allow list");
        define(messages, "A_WF_EGRESS_DENIAL_NON_PUBLIC_IP", "non-public {0}");
        define(messages, "A_WF_EGRESS_DENIAL_PUBLIC_IP", "public {0}");
        define(messages, "A_WF_COMPONENT_CONFIG_INVALID", "invalid config: {0}");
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
    void nullAndEmptyConfigYieldTheDefaultPolicy() throws UnknownHostException {
        for (ObjectNode config : new ObjectNode[]{null, json("{}")}) {
            HttpRequestAcl acl = HttpRequestAcl.fromConfig(config);

            assertNull(acl.checkWithoutDns("http", "example.com", 80));
            assertNull(acl.checkWithoutDns("https", "8.8.8.8", 443));
            assertNull(acl.checkWithoutDns("http", "example.com", -1));
            assertNull(ipDecision(acl, "example.com", "93.184.216.34", "2606:2800:220:1:248:1893:25c8:1946"));
            assertEquals(EgressAclDenial.PROTOCOL, acl.checkWithoutDns("ftp", "example.com", 21).kind());
            assertEquals(EgressAclDenial.PROTOCOL, acl.checkWithoutDns("file", "", -1).kind());
            assertEquals(EgressAclDenial.NON_PUBLIC_IP, denial(acl, "localhost", "127.0.0.1"));
            assertEquals(EgressAclDenial.NON_PUBLIC_IP, denial(acl, "localhost", "::1"));
            assertEquals(EgressAclDenial.NON_PUBLIC_IP, denial(acl, "example.com", "169.254.169.254"));
        }
    }

    @Test
    void savingWithoutValuesPersistsTheCompleteDefaults() {
        assertEquals(json(DEFAULTS), HttpRequestAcl.normalizeForSave(null));
        assertEquals(json(DEFAULTS), HttpRequestAcl.normalizeForSave(json("{}")));
        assertEquals(json(DEFAULTS),
                HttpRequestAcl.normalizeForSave(json("{\"acl_request_scope\":null,\"acl_deny_hosts\":null,"
                        + "\"acl_allow_protocols\":null,\"acl_allow_hosts\":null,\"acl_allow_ports\":null,\"acl_deny_ports\":null}")));
        assertEquals(json(DEFAULTS.replace("\"public\"", "\"private\"")),
                HttpRequestAcl.normalizeForSave(json("{\"acl_request_scope\":\"private\"}")));
    }

    @Test
    void savingNormalizesEntriesAndKeepsUnrelatedKeys() {
        ObjectNode submitted = json("{\"acl_request_scope\":\"PRIVATE\",\"acl_allow_hosts\":[\"NAS.local\"],"
                + "\"acl_deny_hosts\":[\"::1\",\"[fd00::1]/16\",\"10.0.0.0/8\",\"My.NAS.local\",\".Corp.Example\"],"
                + "\"acl_deny_ports\":[8080,443,8080],\"timeout\":30}");

        ObjectNode saved = HttpRequestAcl.normalizeForSave(submitted);

        assertEquals(json("{\"acl_request_scope\":\"private\",\"acl_allow_protocols\":[\"http\",\"https\"],"
                + "\"acl_allow_hosts\":[\"nas.local\"],\"acl_allow_ports\":[],"
                + "\"acl_deny_hosts\":[\"::1\",\"fd00::1/16\",\"10.0.0.0/8\",\"my.nas.local\",\".corp.example\"],"
                + "\"acl_deny_ports\":[8080,443],\"timeout\":30}"), saved);
        assertEquals("PRIVATE", submitted.get("acl_request_scope").asString());
        assertEquals(3, submitted.get("acl_deny_ports").size());
        assertEquals(json("{\"acl_request_scope\":\"all\",\"acl_allow_protocols\":[\"https\"],"
                + "\"acl_allow_hosts\":[\"::1\",\"10.0.0.1\",\"fd00::/8\",\"my_nas\",\"example.com\"],"
                + "\"acl_allow_ports\":[1,65535],\"acl_deny_hosts\":[],\"acl_deny_ports\":[]}"),
                HttpRequestAcl.normalizeForSave(json("{\"acl_request_scope\":\"ALL\","
                        + "\"acl_allow_protocols\":[\"HTTPS\"],\"acl_allow_hosts\":[\"[::1]\",\"10.0.0.1/32\","
                        + "\"fd00::/8\",\"my_nas\",\"example.com\"],\"acl_allow_ports\":[1,65535]}")));
    }

    @ParameterizedTest
    @ValueSource(strings = {
            "{\"acl_mode\":\"private\"}",
            "{\"acl_request_scope\":\"whitelist\"}",
            "{\"acl_request_scope\":1}",
            "{\"acl_allow_protocols\":\"http\"}",
            "{\"acl_allow_protocols\":[\"http\",\"ftp\"]}",
            "{\"acl_allow_protocols\":[1]}",
            "{\"acl_allow_hosts\":\"example.com\"}",
            "{\"acl_allow_hosts\":[\"*.example.com\"]}",
            "{\"acl_allow_hosts\":[\"http://example.com\"]}",
            "{\"acl_allow_hosts\":[\"example.com/8\"]}",
            "{\"acl_allow_hosts\":[\"10.0.0.0/33\"]}",
            "{\"acl_allow_hosts\":[\"10.0.0.1/8/24\"]}",
            "{\"acl_allow_hosts\":[\"fd00::/129\"]}",
            "{\"acl_allow_hosts\":[\"\"]}",
            "{\"acl_allow_hosts\":[null]}",
            "{\"acl_allow_ports\":[8080]}",
            "{\"acl_allow_ports\":[80.5]}",
            "{\"acl_allow_ports\":[0]}",
            "{\"acl_allow_ports\":[65536]}",
            "{\"acl_deny_ports\":[\"80\"]}",
            "{\"acl_deny_ports\":80}"})
    void invalidValuesAreRejectedWhenSaved(String invalid) {
        BaseException error = assertThrows(BaseException.class,
                () -> HttpRequestAcl.normalizeForSave(json(invalid)));

        assertEquals(ErrorEnum.A_WF_COMPONENT_CONFIG_INVALID.getCode(), error.getCode());
        assertTrue(error.getMessage().startsWith(ErrorEnum.A_WF_COMPONENT_CONFIG_INVALID.getCode()
                + ": invalid config: "), error.getMessage());
    }

    @Test
    void effectiveConfigFillsOnlyTheMissingKeys() {
        ObjectNode stored = json("{\"acl_request_scope\":\"none\",\"acl_allow_hosts\":[\"API.Example.com\"]}");

        ObjectNode effective = HttpRequestAcl.withDefaults(stored);

        assertEquals(json("{\"acl_request_scope\":\"none\",\"acl_allow_protocols\":[\"http\",\"https\"],"
                + "\"acl_allow_hosts\":[\"API.Example.com\"],\"acl_allow_ports\":[],\"acl_deny_hosts\":[],"
                + "\"acl_deny_ports\":[]}"), effective);
        assertEquals(json("{\"acl_request_scope\":\"none\",\"acl_allow_hosts\":[\"API.Example.com\"]}"), stored);
        assertEquals(json(DEFAULTS), HttpRequestAcl.withDefaults(null));
        assertEquals(json(DEFAULTS), HttpRequestAcl.withDefaults(json("{\"acl_deny_ports\":null}")));
    }

    @Test
    void invalidStoredPolicyFallsBackToTheDefaultAsAWhole() throws UnknownHostException {
        List<String> invalidPolicies = List.of("{\"acl_request_scope\":\"whitelist\"}",
                "{\"acl_request_scope\":\"none\",\"acl_deny_hosts\":[\"http://x\"]}",
                "{\"acl_request_scope\":\"all\",\"acl_allow_ports\":[8080]}");

        for (String invalid : invalidPolicies) {
            HttpRequestAcl acl = HttpRequestAcl.fromConfig(json(invalid));

            assertNull(acl.checkResolved("8.8.8.8", ips("8.8.8.8"), true));
            assertEquals(EgressAclDenial.NON_PUBLIC_IP, denial(acl, "x", "10.0.0.1"));
        }
    }

    @Test
    void publicScopeAllowsPublicAddressesOnly() throws UnknownHostException {
        HttpRequestAcl acl = policy("{\"acl_request_scope\":\"public\"}");

        assertNull(ipDecision(acl, "example.com", "93.184.216.34"));
        assertNull(ipDecision(acl, "example.com", "2606:2800:220:1:248:1893:25c8:1946"));
        assertNull(ipDecision(acl, "example.com", "64:ff9b::808:808"));
        assertEquals(new Denial(EgressAclDenial.NON_PUBLIC_IP, "10.0.0.1"), ipDecision(acl, "example.com", "10.0.0.1"));
        assertEquals(new Denial(EgressAclDenial.NON_PUBLIC_IP, "127.0.0.1"), ipDecision(acl, "localhost", "127.0.0.1"));
        assertEquals(EgressAclDenial.NON_PUBLIC_IP, denial(acl, "example.com", "fe80::1"));
        assertEquals(EgressAclDenial.NON_PUBLIC_IP, denial(acl, "example.com", "64:ff9b::c0a8:101"));
        assertEquals(EgressAclDenial.NON_PUBLIC_IP, denial(acl, "example.com", "93.184.216.34", "192.168.1.1"));
    }

    @Test
    void allowListExceptionsOverrideTheScope() throws UnknownHostException {
        HttpRequestAcl byName = policy("{\"acl_allow_hosts\":[\"nas.example.com\"]}");
        assertNull(ipDecision(byName, "nas.example.com", "192.168.1.10"));
        assertNull(ipDecision(byName, "NAS.Example.COM.", "192.168.1.10"));
        assertEquals(EgressAclDenial.NON_PUBLIC_IP, denial(byName, "other.example.com", "192.168.1.10"));
        assertEquals(EgressAclDenial.NON_PUBLIC_IP, denial(byName, "nas.example.com.evil.net", "192.168.1.10"));

        HttpRequestAcl byBlock = policy("{\"acl_allow_hosts\":[\"10.0.0.0/24\",\"fd00::/8\"]}");
        assertNull(ipDecision(byBlock, "anything.example.com", "10.0.0.5"));
        assertNull(ipDecision(byBlock, "anything.example.com", "fd12::1"));
        assertEquals(EgressAclDenial.NON_PUBLIC_IP, denial(byBlock, "anything.example.com", "10.1.0.5"));
        assertEquals(EgressAclDenial.NON_PUBLIC_IP, denial(byBlock, "anything.example.com", "10.0.0.5", "192.168.1.1"));
    }

    @Test
    void allowListAppliesToItsPortsOnly() throws UnknownHostException {
        HttpRequestAcl acl = policy("{\"acl_allow_hosts\":[\"nas.example.com\"],\"acl_allow_ports\":[8080,8443]}");

        assertTrue(acl.allowRuleCoversPort(8080));
        assertTrue(acl.allowRuleCoversPort(8443));
        assertFalse(acl.allowRuleCoversPort(9090));
        assertNull(ipDecision(acl, "nas.example.com", "192.168.1.10"));
        assertEquals(EgressAclDenial.NON_PUBLIC_IP,
                acl.checkResolved("nas.example.com", ips("192.168.1.10"), false).kind());
        assertTrue(policy("{\"acl_allow_hosts\":[\"nas.example.com\"]}").allowRuleCoversPort(9090));
        assertTrue(policy(DEFAULTS).allowRuleCoversPort(9090));
    }

    @Test
    void privateScopeAllowsNonPublicAddressesOnly() throws UnknownHostException {
        HttpRequestAcl acl = policy("{\"acl_request_scope\":\"private\"}");

        assertNull(acl.checkWithoutDns("http", "nas.local", 80));
        assertNull(ipDecision(acl, "nas.local", "192.168.1.10"));
        assertNull(ipDecision(acl, "nas.local", "fe80::1"));
        assertEquals(new Denial(EgressAclDenial.PUBLIC_IP, "8.8.8.8"), ipDecision(acl, "example.com", "8.8.8.8"));
        assertEquals(EgressAclDenial.PUBLIC_IP, denial(acl, "example.com", "8.8.8.8", "10.0.0.1"));
    }

    @Test
    void allScopeAllowsEveryAddressWhileNoneAllowsOnlyTheAllowList() throws UnknownHostException {
        HttpRequestAcl all = policy("{\"acl_request_scope\":\"all\"}");
        assertNull(ipDecision(all, "localhost", "127.0.0.1", "::1"));
        assertNull(ipDecision(all, "example.com", "8.8.8.8"));
        assertNull(all.checkResolved("example.com", null, true));
        assertNull(all.checkResolved("example.com", new InetAddress[0], true));

        HttpRequestAcl none = policy("{\"acl_request_scope\":\"none\",\"acl_allow_hosts\":[\"api.example.com\"]}");
        assertNull(ipDecision(none, "api.example.com", "8.8.8.8"));
        assertNull(ipDecision(none, "api.example.com", "10.0.0.1"));
        assertEquals(new Denial(EgressAclDenial.NOT_ALLOWED, "8.8.8.8"), ipDecision(none, "other.example.com", "8.8.8.8"));

        HttpRequestAcl closed = policy("{\"acl_request_scope\":\"none\"}");
        assertEquals(EgressAclDenial.NOT_ALLOWED, denial(closed, "example.com", "8.8.8.8"));
        assertEquals(EgressAclDenial.NOT_ALLOWED, closed.checkResolved("example.com", null, true).kind());
        assertEquals(EgressAclDenial.NOT_ALLOWED, closed.checkResolved("example.com", new InetAddress[0], true).kind());
    }

    @Test
    void protocolPortAndDenyHostRulesAreDecidedWithoutDns() {
        HttpRequestAcl acl = policy("{\"acl_allow_protocols\":[\"https\"],\"acl_deny_ports\":[9999],"
                + "\"acl_deny_hosts\":[\"evil.example.com\",\".corp.example\",\"10.0.0.1\",\"fd00::/8\"]}");

        assertNull(acl.checkWithoutDns("https", "example.com", 443));
        assertNull(acl.checkWithoutDns("https", "notcorp.example", 443));
        assertNull(acl.checkWithoutDns("https", "corp.example.evil.net", 443));
        assertEquals(EgressAclDenial.PROTOCOL, acl.checkWithoutDns("http", "example.com", 443).kind());
        assertEquals(EgressAclDenial.PROTOCOL, acl.checkWithoutDns("ftp", "example.com", 443).kind());
        assertEquals(EgressAclDenial.DENIED_PORT, acl.checkWithoutDns("https", "example.com", 9999).kind());
        assertEquals(EgressAclDenial.DENIED_HOST, acl.checkWithoutDns("https", "evil.example.com", 443).kind());
        assertEquals(EgressAclDenial.DENIED_HOST, acl.checkWithoutDns("https", "EVIL.Example.COM.", 443).kind());
        assertEquals(EgressAclDenial.DENIED_HOST, acl.checkWithoutDns("https", "a.b.corp.example", 443).kind());
        assertEquals(EgressAclDenial.DENIED_HOST, acl.checkWithoutDns("https", "corp.example", 443).kind());
    }

    @Test
    void addressRulesAreDecidedOnTheResolvedAddresses() throws UnknownHostException {
        HttpRequestAcl acl = policy("{\"acl_request_scope\":\"all\","
                + "\"acl_deny_hosts\":[\"10.0.0.1\",\"fd00::/8\",\"169.254.169.254/32\"]}");

        assertEquals(new Denial(EgressAclDenial.DENIED_HOST, "10.0.0.1"), ipDecision(acl, "10.0.0.1", "10.0.0.1"));
        assertEquals(new Denial(EgressAclDenial.DENIED_HOST, "169.254.169.254"),
                ipDecision(acl, "metadata.google.internal", "169.254.169.254"));
        assertEquals(new Denial(EgressAclDenial.DENIED_HOST, "10.0.0.1"), acl.checkWithoutDns("https", "10.0.0.1", 443));
        assertEquals(EgressAclDenial.DENIED_HOST, denial(acl, "nas.local", "fd12::1"));
        assertEquals(EgressAclDenial.DENIED_HOST, denial(acl, "nas.local", "10.0.0.2", "10.0.0.1"));
        assertNull(ipDecision(acl, "nas.local", "10.0.0.2"));
        assertNull(ipDecision(acl, "nas.local", "10.0.0.2", "10.0.0.3"));
    }

    @Test
    void denyListsWinOverAllowListsAndScope() throws UnknownHostException {
        HttpRequestAcl acl = policy("{\"acl_request_scope\":\"all\",\"acl_allow_hosts\":[\".corp.example\"],"
                + "\"acl_deny_hosts\":[\"secret.corp.example\",\"169.254.169.254\"],\"acl_deny_ports\":[22]}");

        assertEquals(EgressAclDenial.DENIED_HOST, acl.checkWithoutDns("http", "secret.corp.example", 80).kind());
        assertEquals(EgressAclDenial.DENIED_PORT, acl.checkWithoutDns("http", "api.corp.example", 22).kind());
        assertNull(acl.checkWithoutDns("http", "api.corp.example", 80));
        assertNull(ipDecision(acl, "api.corp.example", "10.1.2.3"));
        assertEquals(EgressAclDenial.DENIED_HOST, denial(acl, "api.corp.example", "169.254.169.254"));

        HttpRequestAcl closed = policy("{\"acl_request_scope\":\"none\",\"acl_allow_hosts\":[\".corp.example\"],"
                + "\"acl_deny_hosts\":[\"secret.corp.example\"]}");
        assertNull(ipDecision(closed, "api.corp.example", "8.8.8.8"));
        assertEquals(EgressAclDenial.DENIED_HOST, closed.checkWithoutDns("http", "secret.corp.example", 80).kind());
    }

    @Test
    void domainRulesMatchTheExactNameOrWholeSubdomains() throws UnknownHostException {
        HttpRequestAcl exact = policy("{\"acl_request_scope\":\"none\",\"acl_allow_hosts\":[\"api.example.com\"]}");
        assertNull(ipDecision(exact, "api.example.com", "8.8.8.8"));
        assertEquals(EgressAclDenial.NOT_ALLOWED, denial(exact, "a.api.example.com", "8.8.8.8"));
        assertEquals(EgressAclDenial.NOT_ALLOWED, denial(exact, "notapi.example.com", "8.8.8.8"));

        HttpRequestAcl subdomains = policy("{\"acl_request_scope\":\"none\",\"acl_allow_hosts\":[\".example.com\"]}");
        assertNull(ipDecision(subdomains, "example.com", "8.8.8.8"));
        assertNull(ipDecision(subdomains, "a.b.example.com", "8.8.8.8"));
        assertEquals(EgressAclDenial.NOT_ALLOWED, denial(subdomains, "notexample.com", "8.8.8.8"));
        assertEquals(EgressAclDenial.NOT_ALLOWED, denial(subdomains, "a.example.com.evil.net", "8.8.8.8"));
    }

    @Test
    void denialMessagesCarryTheirArguments() {
        assertEquals("protocol ftp", EgressAclDenial.PROTOCOL.message("ftp"));
        assertEquals("port 9999", EgressAclDenial.DENIED_PORT.message(9999));
        assertEquals("host denied", EgressAclDenial.DENIED_HOST.message());
        assertEquals("not on the allow list", EgressAclDenial.NOT_ALLOWED.message());
        assertEquals("non-public 10.0.0.1", new Denial(EgressAclDenial.NON_PUBLIC_IP, "10.0.0.1").message());
        assertEquals("public 8.8.8.8", new Denial(EgressAclDenial.PUBLIC_IP, "8.8.8.8").message());
    }

    @Test
    void everyReasonHasTextInBothLanguageBundlesWithMatchingPlaceholders() throws IOException {
        Properties english = bundle("i18n/messages.properties");
        Properties chinese = bundle("i18n/messages_zh_CN.properties");
        List<String> keys = new ArrayList<>(List.of("A_WF_HTTP_TARGET_BLOCKED", "A_WF_COMPONENT_CONFIG_INVALID",
                "B_WF_NODE_ERROR"));
        for (EgressAclDenial denial : EgressAclDenial.values()) {
            keys.add(denial.infoKey());
        }

        for (String key : keys) {
            assertTrue(StringUtils.isNotBlank(english.getProperty(key)), key);
            assertTrue(StringUtils.isNotBlank(chinese.getProperty(key)), key);
            assertEquals(placeholders(english.getProperty(key)), placeholders(chinese.getProperty(key)), key);
        }
    }

    private static HttpRequestAcl policy(String config) {
        return HttpRequestAcl.fromConfig(json(config));
    }

    private static Denial ipDecision(HttpRequestAcl acl, String host, String... literals)
            throws UnknownHostException {
        return acl.checkResolved(host, ips(literals), true);
    }

    private static EgressAclDenial denial(HttpRequestAcl acl, String host, String... literals) throws UnknownHostException {
        Denial decision = ipDecision(acl, host, literals);
        return null == decision ? null : decision.kind();
    }

    private static InetAddress[] ips(String... literals) throws UnknownHostException {
        InetAddress[] result = new InetAddress[literals.length];
        for (int i = 0; i < literals.length; i++) {
            result[i] = InetAddress.getByName(literals[i]);
        }
        return result;
    }

    private static ObjectNode json(String text) {
        return (ObjectNode) JsonUtil.toJsonNode(text);
    }

    private static int placeholders(String text) {
        return (int) PLACEHOLDER.matcher(text).results().count();
    }

    private static Properties bundle(String resource) throws IOException {
        try (InputStream stream = HttpRequestAclTest.class.getClassLoader().getResourceAsStream(resource);
             Reader reader = new InputStreamReader(stream, StandardCharsets.UTF_8)) {
            Properties properties = new Properties();
            properties.load(reader);
            return properties;
        }
    }

    private static void define(StaticMessageSource messages, String key, String pattern) {
        messages.addMessage(key, Locale.ROOT, pattern);
        messages.addMessage(key, Locale.getDefault(), pattern);
    }
}
