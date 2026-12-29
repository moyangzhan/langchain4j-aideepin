package com.moyz.adi.common.security.acl;

import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.IPAddressUtil;
import com.moyz.adi.common.util.JsonUtil;
import lombok.extern.slf4j.Slf4j;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.net.InetAddress;
import java.util.*;

/**
 * Egress policy for outbound connections, whether the target comes from user configuration or from a model response.
 * A consumer binds its own protocol set and keeps the acl_ keys in its own config.
 * A target (protocol, host, port) flows through the rules in order.
 * The first hit ends the flow with a verdict; a miss passes the target on to the next rule:
 * 1. protocol: the protocol is outside the bound set. Hit: denied. Miss: go on to rule 2
 * 2. deny lists: the port is on acl_deny_ports or the host is on acl_deny_hosts.
 *    Hit: denied. Miss: go on to rule 3
 * 3. allow exemption: the host is on acl_allow_hosts and acl_allow_ports covers the port
 *    (an empty acl_allow_ports covers every port). Hit: allowed, and rule 4 is skipped.
 *    Miss: go on to rule 4. An empty acl_allow_hosts never hits
 * 4. request scope: the end of the flow. A target that misses rules 1-3 always lands here;
 *    acl_request_scope gives the final verdict:
 *    * public: allows public IPs only
 *    * private: allows non-public IPs only
 *    * none: denies everything
 *    * all: allows everything
 */
@Slf4j
public class EgressAcl {

    public static final String SCOPE_KEY = "acl_request_scope";

    public static final String ALLOW_PROTOCOLS_KEY = "acl_allow_protocols";

    public static final String ALLOW_HOSTS_KEY = "acl_allow_hosts";

    public static final String ALLOW_PORTS_KEY = "acl_allow_ports";

    public static final String DENY_HOSTS_KEY = "acl_deny_hosts";

    public static final String DENY_PORTS_KEY = "acl_deny_ports";

    private static final String KEY_PREFIX = "acl_";

    private static final List<String> ACL_KEYS = List.of(SCOPE_KEY, ALLOW_PROTOCOLS_KEY, ALLOW_HOSTS_KEY,
            ALLOW_PORTS_KEY, DENY_HOSTS_KEY, DENY_PORTS_KEY);

    private static final int MAX_PORT = 65535;

    private final EgressAclScope scope;

    private final List<String> protocols;

    private final List<HostRule> allowHosts;

    private final Set<Integer> allowPorts;

    private final List<HostRule> denyHosts;

    private final Set<Integer> denyPorts;

    /**
     * Parses the acl_ keys of the config; a null config yields the default policy with the
     * consumer's protocol set.
     *
     * @throws IllegalArgumentException when any acl_ key is invalid
     */
    protected EgressAcl(ObjectNode config, List<String> supportedProtocols) {
        if (null == config) {
            this.scope = EgressAclScope.PUBLIC;
            this.protocols = List.copyOf(supportedProtocols);
            this.allowHosts = List.of();
            this.allowPorts = Set.of();
            this.denyHosts = List.of();
            this.denyPorts = Set.of();
            return;
        }
        require(config.isObject(), "config must be a JSON object");
        rejectUnknownKeys(config);
        this.scope = config.hasNonNull(SCOPE_KEY) ? EgressAclScope.of(text(config, SCOPE_KEY)) : EgressAclScope.PUBLIC;
        this.protocols = config.hasNonNull(ALLOW_PROTOCOLS_KEY)
                ? strings(config, ALLOW_PROTOCOLS_KEY) : List.copyOf(supportedProtocols);
        require(new HashSet<>(supportedProtocols).containsAll(protocols),
                ALLOW_PROTOCOLS_KEY + " may only contain " + String.join(" and ", supportedProtocols));
        this.allowHosts = hostRules(config, ALLOW_HOSTS_KEY);
        this.allowPorts = ports(config, ALLOW_PORTS_KEY);
        require(allowPorts.isEmpty() || !allowHosts.isEmpty(), ALLOW_PORTS_KEY + " needs a non-empty " + ALLOW_HOSTS_KEY);
        this.denyHosts = hostRules(config, DENY_HOSTS_KEY);
        this.denyPorts = ports(config, DENY_PORTS_KEY);
    }

    /**
     * Validates the acl_ keys and fills in defaults; returns the config to persist, leaving any
     * other key untouched.
     *
     * @throws BaseException A_WF_COMPONENT_CONFIG_INVALID when any acl_ key is invalid
     */
    public static ObjectNode normalizeForSave(ObjectNode componentConfig, List<String> supportedProtocols) {
        try {
            ObjectNode normalized = null == componentConfig ? JsonUtil.createObjectNode() : componentConfig.deepCopy();
            ObjectNode aclNode = toConfig(new EgressAcl(componentConfig, supportedProtocols));
            normalized.remove(ACL_KEYS);
            for (String key : ACL_KEYS) {
                normalized.set(key, aclNode.get(key));
            }
            return normalized;
        } catch (IllegalArgumentException e) {
            throw new BaseException(ErrorEnum.A_WF_COMPONENT_CONFIG_INVALID, e.getMessage());
        }
    }

    /**
     * Returns a copy of the config with missing acl_ defaults filled in; existing keys and the
     * argument itself are left untouched.
     */
    public static ObjectNode withDefaults(ObjectNode componentConfig, List<String> supportedProtocols) {
        ObjectNode merged = null == componentConfig ? JsonUtil.createObjectNode() : componentConfig.deepCopy();
        ObjectNode defaults = toConfig(new EgressAcl(null, supportedProtocols));
        for (String key : ACL_KEYS) {
            if (!merged.hasNonNull(key)) {
                merged.set(key, defaults.get(key));
            }
        }
        return merged;
    }

    /**
     * Writes the policy as a config object, the inverse of the constructor parse.
     */
    private static ObjectNode toConfig(EgressAcl acl) {
        ObjectNode node = JsonUtil.createObjectNode();
        node.put(SCOPE_KEY, acl.scope.name().toLowerCase(Locale.ROOT));
        ArrayNode protocols = node.putArray(ALLOW_PROTOCOLS_KEY);
        for (String protocol : acl.protocols) {
            protocols.add(protocol);
        }
        ArrayNode allowHosts = node.putArray(ALLOW_HOSTS_KEY);
        for (HostRule rule : acl.allowHosts) {
            allowHosts.add(rule.toText());
        }
        ArrayNode allowPorts = node.putArray(ALLOW_PORTS_KEY);
        for (Integer port : acl.allowPorts) {
            allowPorts.add(port);
        }
        ArrayNode denyHosts = node.putArray(DENY_HOSTS_KEY);
        for (HostRule rule : acl.denyHosts) {
            denyHosts.add(rule.toText());
        }
        ArrayNode denyPorts = node.putArray(DENY_PORTS_KEY);
        for (Integer port : acl.denyPorts) {
            denyPorts.add(port);
        }
        return node;
    }

    private static void rejectUnknownKeys(ObjectNode config) {
        for (Map.Entry<String, JsonNode> entry : config.properties()) {
            if (entry.getKey().startsWith(KEY_PREFIX) && !ACL_KEYS.contains(entry.getKey())) {
                throw invalid("unknown key " + entry.getKey());
            }
        }
    }

    private static String text(ObjectNode config, String key) {
        JsonNode node = config.get(key);
        require(null != node && node.isString(), key + " must be a string");
        return node.asString().trim().toLowerCase(Locale.ROOT);
    }

    private static List<String> strings(ObjectNode config, String key) {
        List<String> values = new ArrayList<>();
        JsonNode node = config.get(key);
        if (null == node || node.isNull()) {
            return values;
        }
        require(node.isArray(), key + " must be an array");
        for (JsonNode item : node.values()) {
            require(item.isString(), key + " must contain strings only");
            values.add(item.asString().trim().toLowerCase(Locale.ROOT));
        }
        return values;
    }

    private static Set<Integer> ports(ObjectNode config, String key) {
        Set<Integer> ports = new LinkedHashSet<>();
        JsonNode node = config.get(key);
        if (null == node || node.isNull()) {
            return ports;
        }
        require(node.isArray(), key + " must be an array");
        for (JsonNode item : node.values()) {
            require(item.isIntegralNumber(), key + " must contain integers only");
            int port = item.intValue();
            require(port >= 1 && port <= MAX_PORT, key + " entries must be between 1 and " + MAX_PORT);
            ports.add(port);
        }
        return ports;
    }

    private static List<HostRule> hostRules(ObjectNode config, String key) {
        List<String> entries = strings(config, key);
        List<HostRule> rules = new ArrayList<>();
        for (int i = 0; i < entries.size(); i++) {
            try {
                rules.add(HostRule.of(entries.get(i)));
            } catch (IllegalArgumentException e) {
                throw invalid(key + "[" + i + "]: " + e.getMessage());
            }
        }
        return rules;
    }

    private static void require(boolean condition, String detail) {
        if (!condition) {
            throw invalid(detail);
        }
    }

    private static IllegalArgumentException invalid(String detail) {
        return new IllegalArgumentException(detail);
    }

    /**
     * Decides everything decidable without a name-service lookup: the protocol and port rules,
     * the deny-host rules matched against the host itself, and, for a host that is an IP address,
     * the full decision on that address.
     * Null is a final allow for a host that is an IP address: the address has already gone
     * through {@link #checkResolved}. For a domain name, null leaves the address side unjudged;
     * the caller completes it with a {@link #checkResolved} call on the resolved IPs.
     */
    public Denial checkWithoutDns(String protocol, String host, int port) {
        if (!protocols.contains(protocol)) {
            return new Denial(EgressAclDenial.PROTOCOL, protocol);
        }
        if (denyPorts.contains(port)) {
            return new Denial(EgressAclDenial.DENIED_PORT, String.valueOf(port));
        }
        if (matchesAnyDomain(denyHosts, normalizeHost(host))) {
            return new Denial(EgressAclDenial.DENIED_HOST, host);
        }
        InetAddress address = IPAddressUtil.toInetAddress(host);
        if (null != address) {
            return checkResolved(host, new InetAddress[]{address}, allowRuleCoversPort(port));
        }
        return null;
    }

    /**
     * Returns whether the allow-list rule applies to the given port,
     * i.e. acl_allow_ports is empty or contains it.
     */
    public boolean allowRuleCoversPort(int port) {
        return allowPorts.isEmpty() || allowPorts.contains(port);
    }

    /**
     * Completes the decision on the given IPs.
     * They may come from DNS or from parsing the host itself.
     * The same target must have passed {@link #checkWithoutDns} first.
     * Null means the target is allowed.
     */
    public Denial checkResolved(String host, InetAddress[] ips, boolean allowRuleCoversPort) {
        InetAddress denied = firstMatch(denyHosts, ips);
        if (null != denied) {
            return new Denial(EgressAclDenial.DENIED_HOST, denied.getHostAddress());
        }
        if (allowRuleCoversPort && isAllowed(normalizeHost(host), ips)) {
            return null;
        }
        return scope.rejects(ips);
    }

    private boolean isAllowed(String host, InetAddress[] ips) {
        if (allowHosts.isEmpty()) {
            return false;
        }
        if (matchesAnyDomain(allowHosts, host)) {
            return true;
        }
        if (null == ips || ips.length == 0) {
            return false;
        }
        for (InetAddress ip : ips) {
            if (!matchesAnyIp(allowHosts, ip)) {
                return false;
            }
        }
        return true;
    }

    private static boolean matchesAnyDomain(List<HostRule> rules, String host) {
        return rules.stream().anyMatch(rule -> rule.matchesDomain(host));
    }

    private static boolean matchesAnyIp(List<HostRule> rules, InetAddress ip) {
        return rules.stream().anyMatch(rule -> rule.matchesIp(ip));
    }

    private static InetAddress firstMatch(List<HostRule> rules, InetAddress[] ips) {
        if (null == ips) {
            return null;
        }
        for (InetAddress ip : ips) {
            if (matchesAnyIp(rules, ip)) {
                return ip;
            }
        }
        return null;
    }

    private static String normalizeHost(String host) {
        String normalized = null == host ? "" : host.toLowerCase(Locale.ROOT);
        return normalized.endsWith(".") ? normalized.substring(0, normalized.length() - 1) : normalized;
    }

    /**
     * One denial of a target, carrying the offending value so the message is ready to display.
     */
    public record Denial(EgressAclDenial kind, String detail) {

        public String message() {
            return kind.message(detail);
        }
    }
}
