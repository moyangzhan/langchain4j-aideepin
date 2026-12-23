package com.moyz.adi.common.workflow.node.httprequest;

import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import com.moyz.adi.common.workflow.node.httprequest.HttpRequestAcl.AddressDenial;
import com.moyz.adi.common.workflow.node.httprequest.HttpRequestAcl.Denial;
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
        define(messages, "A_WF_HTTP_DENIAL_PROTOCOL", "protocol {0}");
        define(messages, "A_WF_HTTP_DENIAL_PORT", "port {0}");
        define(messages, "A_WF_HTTP_DENIAL_HOST", "host denied");
        define(messages, "A_WF_HTTP_DENIAL_NOT_ALLOWED", "not on the allow list");
        define(messages, "A_WF_HTTP_DENIAL_NON_PUBLIC_ADDRESS", "non-public {0}");
        define(messages, "A_WF_HTTP_DENIAL_PUBLIC_ADDRESS", "public {0}");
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

            assertNull(acl.checkTarget("http", "example.com", 80));
            assertNull(acl.checkTarget("https", "8.8.8.8", 443));
            assertNull(acl.checkTarget("http", "example.com", -1));
            assertNull(addressDecision(acl, "example.com", "93.184.216.34", "2606:2800:220:1:248:1893:25c8:1946"));
            assertEquals(Denial.PROTOCOL, acl.checkTarget("ftp", "example.com", 21));
            assertEquals(Denial.PROTOCOL, acl.checkTarget("file", "", -1));
            assertEquals(Denial.NON_PUBLIC_ADDRESS, denial(acl, "localhost", "127.0.0.1"));
            assertEquals(Denial.NON_PUBLIC_ADDRESS, denial(acl, "localhost", "::1"));
            assertEquals(Denial.NON_PUBLIC_ADDRESS, denial(acl, "example.com", "169.254.169.254"));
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

            assertNull(acl.checkAddress("8.8.8.8", addresses("8.8.8.8"), true));
            assertEquals(Denial.NON_PUBLIC_ADDRESS, denial(acl, "x", "10.0.0.1"));
        }
    }

    @Test
    void publicScopeAllowsPublicAddressesOnly() throws UnknownHostException {
        HttpRequestAcl acl = policy("{\"acl_request_scope\":\"public\"}");

        assertNull(addressDecision(acl, "example.com", "93.184.216.34"));
        assertNull(addressDecision(acl, "example.com", "2606:2800:220:1:248:1893:25c8:1946"));
        assertNull(addressDecision(acl, "example.com", "64:ff9b::808:808"));
        assertEquals(new AddressDenial(Denial.NON_PUBLIC_ADDRESS, "10.0.0.1"), addressDecision(acl, "example.com", "10.0.0.1"));
        assertEquals(new AddressDenial(Denial.NON_PUBLIC_ADDRESS, "127.0.0.1"), addressDecision(acl, "localhost", "127.0.0.1"));
        assertEquals(Denial.NON_PUBLIC_ADDRESS, denial(acl, "example.com", "fe80::1"));
        assertEquals(Denial.NON_PUBLIC_ADDRESS, denial(acl, "example.com", "64:ff9b::c0a8:101"));
        assertEquals(Denial.NON_PUBLIC_ADDRESS, denial(acl, "example.com", "93.184.216.34", "192.168.1.1"));
    }

    @Test
    void allowListExceptionsOverrideTheScope() throws UnknownHostException {
        HttpRequestAcl byName = policy("{\"acl_allow_hosts\":[\"nas.example.com\"]}");
        assertNull(addressDecision(byName, "nas.example.com", "192.168.1.10"));
        assertNull(addressDecision(byName, "NAS.Example.COM.", "192.168.1.10"));
        assertEquals(Denial.NON_PUBLIC_ADDRESS, denial(byName, "other.example.com", "192.168.1.10"));
        assertEquals(Denial.NON_PUBLIC_ADDRESS, denial(byName, "nas.example.com.evil.net", "192.168.1.10"));

        HttpRequestAcl byBlock = policy("{\"acl_allow_hosts\":[\"10.0.0.0/24\",\"fd00::/8\"]}");
        assertNull(addressDecision(byBlock, "anything.example.com", "10.0.0.5"));
        assertNull(addressDecision(byBlock, "anything.example.com", "fd12::1"));
        assertEquals(Denial.NON_PUBLIC_ADDRESS, denial(byBlock, "anything.example.com", "10.1.0.5"));
        assertEquals(Denial.NON_PUBLIC_ADDRESS, denial(byBlock, "anything.example.com", "10.0.0.5", "192.168.1.1"));
    }

    @Test
    void allowListAppliesToItsPortsOnly() throws UnknownHostException {
        HttpRequestAcl acl = policy("{\"acl_allow_hosts\":[\"nas.example.com\"],\"acl_allow_ports\":[8080,8443]}");

        assertTrue(acl.allowRuleCoversPort(8080));
        assertTrue(acl.allowRuleCoversPort(8443));
        assertFalse(acl.allowRuleCoversPort(9090));
        assertNull(addressDecision(acl, "nas.example.com", "192.168.1.10"));
        assertEquals(Denial.NON_PUBLIC_ADDRESS,
                acl.checkAddress("nas.example.com", addresses("192.168.1.10"), false).denial());
        assertTrue(policy("{\"acl_allow_hosts\":[\"nas.example.com\"]}").allowRuleCoversPort(9090));
        assertTrue(policy(DEFAULTS).allowRuleCoversPort(9090));
    }

    @Test
    void privateScopeAllowsNonPublicAddressesOnly() throws UnknownHostException {
        HttpRequestAcl acl = policy("{\"acl_request_scope\":\"private\"}");

        assertNull(acl.checkTarget("http", "nas.local", 80));
        assertNull(addressDecision(acl, "nas.local", "192.168.1.10"));
        assertNull(addressDecision(acl, "nas.local", "fe80::1"));
        assertEquals(new AddressDenial(Denial.PUBLIC_ADDRESS, "8.8.8.8"), addressDecision(acl, "example.com", "8.8.8.8"));
        assertEquals(Denial.PUBLIC_ADDRESS, denial(acl, "example.com", "8.8.8.8", "10.0.0.1"));
    }

    @Test
    void allScopeAllowsEveryAddressWhileNoneAllowsOnlyTheAllowList() throws UnknownHostException {
        HttpRequestAcl all = policy("{\"acl_request_scope\":\"all\"}");
        assertNull(addressDecision(all, "localhost", "127.0.0.1", "::1"));
        assertNull(addressDecision(all, "example.com", "8.8.8.8"));
        assertNull(all.checkAddress("example.com", null, true));
        assertNull(all.checkAddress("example.com", new InetAddress[0], true));

        HttpRequestAcl none = policy("{\"acl_request_scope\":\"none\",\"acl_allow_hosts\":[\"api.example.com\"]}");
        assertNull(addressDecision(none, "api.example.com", "8.8.8.8"));
        assertNull(addressDecision(none, "api.example.com", "10.0.0.1"));
        assertEquals(new AddressDenial(Denial.NOT_ALLOWED, "8.8.8.8"), addressDecision(none, "other.example.com", "8.8.8.8"));

        HttpRequestAcl closed = policy("{\"acl_request_scope\":\"none\"}");
        assertEquals(Denial.NOT_ALLOWED, denial(closed, "example.com", "8.8.8.8"));
        assertEquals(Denial.NOT_ALLOWED, closed.checkAddress("example.com", null, true).denial());
        assertEquals(Denial.NOT_ALLOWED, closed.checkAddress("example.com", new InetAddress[0], true).denial());
    }

    @Test
    void protocolPortAndDenyHostsAreDecidedBeforeResolution() {
        HttpRequestAcl acl = policy("{\"acl_allow_protocols\":[\"https\"],\"acl_deny_ports\":[9999],"
                + "\"acl_deny_hosts\":[\"evil.example.com\",\".corp.example\",\"10.0.0.1\",\"fd00::/8\"]}");

        assertNull(acl.checkTarget("https", "example.com", 443));
        assertNull(acl.checkTarget("https", "notcorp.example", 443));
        assertNull(acl.checkTarget("https", "corp.example.evil.net", 443));
        assertNull(acl.checkTarget("https", "10.0.0.1", 443));
        assertEquals(Denial.PROTOCOL, acl.checkTarget("http", "example.com", 443));
        assertEquals(Denial.PROTOCOL, acl.checkTarget("ftp", "example.com", 443));
        assertEquals(Denial.DENIED_PORT, acl.checkTarget("https", "example.com", 9999));
        assertEquals(Denial.DENIED_HOST, acl.checkTarget("https", "evil.example.com", 443));
        assertEquals(Denial.DENIED_HOST, acl.checkTarget("https", "EVIL.Example.COM.", 443));
        assertEquals(Denial.DENIED_HOST, acl.checkTarget("https", "a.b.corp.example", 443));
        assertEquals(Denial.DENIED_HOST, acl.checkTarget("https", "corp.example", 443));
    }

    @Test
    void addressRulesAreDecidedOnTheResolvedAddresses() throws UnknownHostException {
        HttpRequestAcl acl = policy("{\"acl_request_scope\":\"all\","
                + "\"acl_deny_hosts\":[\"10.0.0.1\",\"fd00::/8\",\"169.254.169.254/32\"]}");

        assertEquals(new AddressDenial(Denial.DENIED_HOST, "10.0.0.1"), addressDecision(acl, "10.0.0.1", "10.0.0.1"));
        assertEquals(new AddressDenial(Denial.DENIED_HOST, "169.254.169.254"),
                addressDecision(acl, "metadata.google.internal", "169.254.169.254"));
        assertEquals(Denial.DENIED_HOST, denial(acl, "nas.local", "fd12::1"));
        assertEquals(Denial.DENIED_HOST, denial(acl, "nas.local", "10.0.0.2", "10.0.0.1"));
        assertNull(addressDecision(acl, "nas.local", "10.0.0.2"));
        assertNull(addressDecision(acl, "nas.local", "10.0.0.2", "10.0.0.3"));
    }

    @Test
    void denyListsWinOverAllowListsAndScope() throws UnknownHostException {
        HttpRequestAcl acl = policy("{\"acl_request_scope\":\"all\",\"acl_allow_hosts\":[\".corp.example\"],"
                + "\"acl_deny_hosts\":[\"secret.corp.example\",\"169.254.169.254\"],\"acl_deny_ports\":[22]}");

        assertEquals(Denial.DENIED_HOST, acl.checkTarget("http", "secret.corp.example", 80));
        assertEquals(Denial.DENIED_PORT, acl.checkTarget("http", "api.corp.example", 22));
        assertNull(acl.checkTarget("http", "api.corp.example", 80));
        assertNull(addressDecision(acl, "api.corp.example", "10.1.2.3"));
        assertEquals(Denial.DENIED_HOST, denial(acl, "api.corp.example", "169.254.169.254"));

        HttpRequestAcl closed = policy("{\"acl_request_scope\":\"none\",\"acl_allow_hosts\":[\".corp.example\"],"
                + "\"acl_deny_hosts\":[\"secret.corp.example\"]}");
        assertNull(addressDecision(closed, "api.corp.example", "8.8.8.8"));
        assertEquals(Denial.DENIED_HOST, closed.checkTarget("http", "secret.corp.example", 80));
    }

    @Test
    void domainRulesMatchTheExactNameOrWholeSubdomains() throws UnknownHostException {
        HttpRequestAcl exact = policy("{\"acl_request_scope\":\"none\",\"acl_allow_hosts\":[\"api.example.com\"]}");
        assertNull(addressDecision(exact, "api.example.com", "8.8.8.8"));
        assertEquals(Denial.NOT_ALLOWED, denial(exact, "a.api.example.com", "8.8.8.8"));
        assertEquals(Denial.NOT_ALLOWED, denial(exact, "notapi.example.com", "8.8.8.8"));

        HttpRequestAcl subdomains = policy("{\"acl_request_scope\":\"none\",\"acl_allow_hosts\":[\".example.com\"]}");
        assertNull(addressDecision(subdomains, "example.com", "8.8.8.8"));
        assertNull(addressDecision(subdomains, "a.b.example.com", "8.8.8.8"));
        assertEquals(Denial.NOT_ALLOWED, denial(subdomains, "notexample.com", "8.8.8.8"));
        assertEquals(Denial.NOT_ALLOWED, denial(subdomains, "a.example.com.evil.net", "8.8.8.8"));
    }

    @Test
    void denialMessagesCarryTheirArguments() {
        assertEquals("protocol ftp", Denial.PROTOCOL.message("ftp"));
        assertEquals("port 9999", Denial.DENIED_PORT.message(9999));
        assertEquals("host denied", Denial.DENIED_HOST.message());
        assertEquals("not on the allow list", Denial.NOT_ALLOWED.message());
        assertEquals("non-public 10.0.0.1", new AddressDenial(Denial.NON_PUBLIC_ADDRESS, "10.0.0.1").message());
        assertEquals("public 8.8.8.8", new AddressDenial(Denial.PUBLIC_ADDRESS, "8.8.8.8").message());
    }

    @Test
    void everyReasonHasTextInBothLanguageBundlesWithMatchingPlaceholders() throws IOException {
        Properties english = bundle("i18n/messages.properties");
        Properties chinese = bundle("i18n/messages_zh_CN.properties");
        List<String> keys = new ArrayList<>(List.of("A_WF_HTTP_TARGET_BLOCKED", "A_WF_COMPONENT_CONFIG_INVALID",
                "B_WF_NODE_ERROR"));
        for (Denial denial : Denial.values()) {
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

    private static AddressDenial addressDecision(HttpRequestAcl acl, String host, String... literals)
            throws UnknownHostException {
        return acl.checkAddress(host, addresses(literals), true);
    }

    private static Denial denial(HttpRequestAcl acl, String host, String... literals) throws UnknownHostException {
        AddressDenial decision = addressDecision(acl, host, literals);
        return null == decision ? null : decision.denial();
    }

    private static InetAddress[] addresses(String... literals) throws UnknownHostException {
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
