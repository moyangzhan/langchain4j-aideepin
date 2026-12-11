package com.moyz.adi.common.workflow.node.httprequest;

import com.google.common.net.InetAddresses;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.IPAddressUtil;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import lombok.extern.slf4j.Slf4j;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.net.InetAddress;
import java.net.UnknownHostException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * HTTP 请求组件的访问控制：读写组件配置（component_config）中 acl_ 开头的键，并判定一个请求目标是否放行。
 * 对一个目标按顺序判定，命中即停：
 * 1. 协议不在 acl_allow_protocols 内：拒绝
 * 2. 端口在 acl_deny_ports 内，或主机命中 acl_deny_hosts：拒绝
 * 3. 主机命中 acl_allow_hosts，且 acl_allow_ports 为空或包含该端口：放行
 * 4. 按 acl_request_scope 判定：public 只放行公网地址，private 只放行非公网地址，
 *    none 全部拒绝，all 全部放行
 * <p>
 * Manages the acl_ keys of the HTTP request component's config and decides whether a request
 * target is allowed. Targets are evaluated in order and the first match wins:
 * 1. a protocol outside acl_allow_protocols is denied
 * 2. a port on acl_deny_ports or a host on acl_deny_hosts is denied
 * 3. a host on acl_allow_hosts is allowed when acl_allow_ports is empty or contains the port
 * 4. acl_request_scope decides: public allows public addresses only, private allows non-public
 *    addresses only, none denies everything, all allows everything
 * </p>
 */
@Slf4j
public final class HttpRequestAcl {

    public static final String SCOPE_KEY = "acl_request_scope";

    public static final String ALLOW_PROTOCOLS_KEY = "acl_allow_protocols";

    public static final String ALLOW_HOSTS_KEY = "acl_allow_hosts";

    public static final String ALLOW_PORTS_KEY = "acl_allow_ports";

    public static final String DENY_HOSTS_KEY = "acl_deny_hosts";

    public static final String DENY_PORTS_KEY = "acl_deny_ports";

    private static final String KEY_PREFIX = "acl_";

    private static final List<String> ACL_KEYS = List.of(SCOPE_KEY, ALLOW_PROTOCOLS_KEY, ALLOW_HOSTS_KEY,
            ALLOW_PORTS_KEY, DENY_HOSTS_KEY, DENY_PORTS_KEY);

    private static final List<String> SUPPORTED_PROTOCOLS = List.of("http", "https");

    private static final int MAX_PORT = 65535;

    private static final int MAX_DOMAIN_LENGTH = 253;

    private static final Pattern DOMAIN_PATTERN = Pattern.compile(
            "^(?:[a-z0-9_](?:[a-z0-9_-]{0,61}[a-z0-9_])?\\.)*[a-z0-9_](?:[a-z0-9_-]{0,61}[a-z0-9_])?$");

    private final Scope scope;

    private final List<String> protocols;

    private final List<HostRule> allowHosts;

    private final Set<Integer> allowPorts;

    private final List<HostRule> denyHosts;

    private final Set<Integer> denyPorts;

    private HttpRequestAcl(Scope scope, List<String> protocols, List<HostRule> allowHosts, Set<Integer> allowPorts,
                           List<HostRule> denyHosts, Set<Integer> denyPorts) {
        this.scope = scope;
        this.protocols = protocols;
        this.allowHosts = allowHosts;
        this.allowPorts = allowPorts;
        this.denyHosts = denyHosts;
        this.denyPorts = denyPorts;
    }

    /**
     * 校验并补齐默认值，返回应入库的配置；只规范化 acl_ 键，其他键原样保留。
     * <p>
     * Validates the acl_ keys and fills in defaults; returns the config to persist, leaving any
     * other key untouched.
     * </p>
     *
     * @throws BaseException A_WF_COMPONENT_CONFIG_INVALID 任一 acl_ 键不合法 / when any acl_ key is invalid
     */
    public static ObjectNode normalizeForSave(ObjectNode componentConfig) {
        try {
            ObjectNode normalized = null == componentConfig ? JsonUtil.createObjectNode() : componentConfig.deepCopy();
            ObjectNode aclNode = toConfig(parse(componentConfig));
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
     * 返回补齐缺失 acl_ 默认值的配置副本，已有的键保持原样，不修改入参。
     * <p>
     * Returns a copy of the config with missing acl_ defaults filled in; existing keys and the
     * argument itself are left untouched.
     * </p>
     */
    public static ObjectNode withDefaults(ObjectNode componentConfig) {
        ObjectNode merged = null == componentConfig ? JsonUtil.createObjectNode() : componentConfig.deepCopy();
        ObjectNode defaults = toConfig(defaultAcl());
        for (String key : ACL_KEYS) {
            if (!merged.hasNonNull(key)) {
                merged.set(key, defaults.get(key));
            }
        }
        return merged;
    }

    /**
     * 从组件配置解析策略；任一 acl_ 键不合法时整体回退为默认策略并记录告警。
     * <p>
     * Parses the policy from the component config; if any acl_ key is invalid, the whole config
     * falls back to the default policy and a warning is logged.
     * </p>
     */
    public static HttpRequestAcl fromConfig(ObjectNode config) {
        try {
            return parse(config);
        } catch (IllegalArgumentException e) {
            log.warn("Invalid acl config of the HTTP request component, defaults applied: {}", e.getMessage());
            return defaultAcl();
        }
    }

    private static HttpRequestAcl defaultAcl() {
        return new HttpRequestAcl(Scope.PUBLIC, SUPPORTED_PROTOCOLS, List.of(), Set.of(), List.of(), Set.of());
    }

    private static HttpRequestAcl parse(ObjectNode config) {
        if (null == config) {
            return defaultAcl();
        }
        require(config.isObject(), "config must be a JSON object");
        rejectUnknownKeys(config);
        Scope scope = config.hasNonNull(SCOPE_KEY) ? Scope.of(text(config, SCOPE_KEY)) : Scope.PUBLIC;
        List<String> protocols = config.hasNonNull(ALLOW_PROTOCOLS_KEY)
                ? strings(config, ALLOW_PROTOCOLS_KEY) : SUPPORTED_PROTOCOLS;
        require(SUPPORTED_PROTOCOLS.containsAll(protocols), ALLOW_PROTOCOLS_KEY + " may only contain http and https");
        List<HostRule> allowHosts = hostRules(config, ALLOW_HOSTS_KEY);
        Set<Integer> allowPorts = ports(config, ALLOW_PORTS_KEY);
        require(allowPorts.isEmpty() || !allowHosts.isEmpty(), ALLOW_PORTS_KEY + " needs a non-empty " + ALLOW_HOSTS_KEY);
        return new HttpRequestAcl(scope, protocols, allowHosts, allowPorts,
                hostRules(config, DENY_HOSTS_KEY), ports(config, DENY_PORTS_KEY));
    }

    /**
     * 把策略写成配置对象，是 {@link #parse} 的逆操作；默认策略序列化为
     * {@code {"acl_request_scope":"public","acl_allow_protocols":["http","https"],
     * "acl_allow_hosts":[],"acl_allow_ports":[],"acl_deny_hosts":[],"acl_deny_ports":[]}}。
     * <p>
     * Writes the policy as a config object, the inverse of {@link #parse}; the default policy
     * serializes to the object shown above.
     * </p>
     */
    private static ObjectNode toConfig(HttpRequestAcl acl) {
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
     * 判定协议、端口和主机名层面可确定的拒绝；返回 null 表示目标层面不拒绝，地址层面由
     * {@link #checkAddress} 继续判定。
     * <p>
     * Decides the denials that can be settled from the protocol, port and host name alone; null
     * means no objection at this level and {@link #checkAddress} decides on the addresses.
     * </p>
     */
    Denial checkTarget(String protocol, String host, int port) {
        if (!protocols.contains(protocol)) {
            return Denial.PROTOCOL;
        }
        if (denyPorts.contains(port)) {
            return Denial.DENIED_PORT;
        }
        return matchesDomain(denyHosts, normalizeHost(host)) ? Denial.DENIED_HOST : null;
    }

    /**
     * 主机是 IP 字面量时按该地址完成地址层面的判定，与解析后的判定链一致；不是字面量时返回 null，
     * 由解析后的 {@link #checkAddress} 判定。
     * <p>
     * Completes the address-level decision on the host itself when it is an IP literal, following
     * the same chain as a resolved host; returns null for a host name, which {@link #checkAddress}
     * judges after resolution.
     * </p>
     */
    AddressDenial checkLiteralAddress(String host, int port) {
        InetAddress literal = ipLiteral(host);
        if (null == literal) {
            return null;
        }
        return checkAddress(host, new InetAddress[]{literal}, allowRuleCoversPort(port));
    }

    /**
     * 解析 IP 字面量：标准 IPv4/IPv6，以及 JDK 同样接受的简写和整数形式（如 {@code 127.1}、{@code 10.1}、
     * {@code 2130706433}）。这些写法运行时会被 InetAddress 解析成私网地址，保存时要一并判掉。
     * <p>
     * Parses an IP literal: standard IPv4/IPv6 as well as the abbreviated and integer forms the JDK
     * accepts, such as {@code 127.1}, {@code 10.1} and {@code 2130706433}. These spellings resolve
     * to private addresses at run time, so they are judged on save as well.
     * </p>
     */
    private static InetAddress ipLiteral(String host) {
        if (null == host) {
            return null;
        }
        String literal = host.startsWith("[") && host.endsWith("]") ? host.substring(1, host.length() - 1) : host;
        if (InetAddresses.isInetAddress(literal)) {
            return InetAddresses.forString(literal);
        }
        long value = ipv4Value(literal);
        if (value < 0 || value > 0xFFFFFFFFL) {
            return null;
        }
        byte[] bytes = {(byte) (value >> 24), (byte) (value >> 16), (byte) (value >> 8), (byte) value};
        try {
            return InetAddress.getByAddress(bytes);
        } catch (UnknownHostException e) {
            return null;
        }
    }

    /**
     * 按 JDK 的规则把 1 至 4 段十进制数字转成 IPv4 数值：只有最后一段可以占满剩余位数，
     * 因此 {@code 127.1} 得到 {@code 127.0.0.1}；不是纯十进制写法时返回 -1。
     * <p>
     * Converts the 1-to-4 decimal parts into an IPv4 value by the JDK's rules: only the last part
     * may fill the remaining bits, so {@code 127.1} becomes {@code 127.0.0.1}; returns -1 for
     * anything that is not purely decimal.
     * </p>
     */
    private static long ipv4Value(String host) {
        if (host.isEmpty()) {
            return -1;
        }
        String[] parts = host.split("[.]", -1);
        if (parts.length > 4) {
            return -1;
        }
        long value = 0;
        for (int i = 0; i < parts.length - 1; i++) {
            long number = decimal(parts[i]);
            if (number < 0 || number > 0xFFL) {
                return -1;
            }
            value |= number << (8 * (3 - i));
        }
        long last = decimal(parts[parts.length - 1]);
        long lastLimit = (1L << ((5 - parts.length) * 8)) - 1;
        if (last < 0 || last > lastLimit) {
            return -1;
        }
        return value | last;
    }

    private static long decimal(String part) {
        if (part.isEmpty() || part.length() > 10 || !part.chars().allMatch(Character::isDigit)) {
            return -1;
        }
        try {
            return Long.parseLong(part);
        } catch (NumberFormatException e) {
            return -1;
        }
    }

    /**
     * 判断允许列表规则是否对该端口生效，即 acl_allow_ports 为空或包含该端口。
     * <p>
     * Returns whether the allow-list rule applies to the given port, i.e. acl_allow_ports is
     * empty or contains it.
     * </p>
     */
    boolean allowRuleCoversPort(int port) {
        return allowPorts.isEmpty() || allowPorts.contains(port);
    }

    /**
     * 按解析出的地址完成判定，调用前同一目标须已通过 {@link #checkTarget}；返回 null 表示放行。
     * <p>
     * Completes the decision on the resolved addresses; the same target must have passed
     * {@link #checkTarget} first. Null means the target is allowed.
     * </p>
     */
    AddressDenial checkAddress(String host, InetAddress[] addresses, boolean allowRuleCoversPort) {
        InetAddress denied = firstMatch(denyHosts, addresses);
        if (null != denied) {
            return new AddressDenial(Denial.DENIED_HOST, denied.getHostAddress());
        }
        if (allowRuleCoversPort && isAllowed(normalizeHost(host), addresses)) {
            return null;
        }
        return scope.rejects(addresses);
    }

    private boolean isAllowed(String host, InetAddress[] addresses) {
        if (allowHosts.isEmpty()) {
            return false;
        }
        if (matchesDomain(allowHosts, host)) {
            return true;
        }
        if (null == addresses || addresses.length == 0) {
            return false;
        }
        for (InetAddress address : addresses) {
            if (!matchesAnyAddress(allowHosts, address)) {
                return false;
            }
        }
        return true;
    }

    private static boolean matchesDomain(List<HostRule> rules, String host) {
        return rules.stream().anyMatch(rule -> rule.matchesHost(host));
    }

    private static boolean matchesAnyAddress(List<HostRule> rules, InetAddress address) {
        return rules.stream().anyMatch(rule -> rule.matchesAddress(address));
    }

    private static InetAddress firstMatch(List<HostRule> rules, InetAddress[] addresses) {
        if (null == addresses) {
            return null;
        }
        for (InetAddress address : addresses) {
            if (matchesAnyAddress(rules, address)) {
                return address;
            }
        }
        return null;
    }

    private static String normalizeHost(String host) {
        String normalized = null == host ? "" : host.toLowerCase(Locale.ROOT);
        return normalized.endsWith(".") ? normalized.substring(0, normalized.length() - 1) : normalized;
    }

    public enum Scope {
        ALL, PUBLIC, PRIVATE, NONE;

        static Scope of(String value) {
            for (Scope scope : values()) {
                if (scope.name().equalsIgnoreCase(value)) {
                    return scope;
                }
            }
            throw invalid(SCOPE_KEY + " must be one of all, public, private, none");
        }

        AddressDenial rejects(InetAddress[] addresses) {
            if (this == ALL) {
                return null;
            }
            if (null == addresses || 0 == addresses.length) {
                return new AddressDenial(Denial.NOT_ALLOWED, "");
            }
            for (InetAddress address : addresses) {
                if (this == NONE) {
                    return new AddressDenial(Denial.NOT_ALLOWED, address.getHostAddress());
                }
                boolean nonPublic = IPAddressUtil.isNonPublicAddress(address);
                if (this == PUBLIC && nonPublic) {
                    return new AddressDenial(Denial.NON_PUBLIC_ADDRESS, address.getHostAddress());
                }
                if (this == PRIVATE && !nonPublic) {
                    return new AddressDenial(Denial.PUBLIC_ADDRESS, address.getHostAddress());
                }
            }
            return null;
        }
    }

    public enum Denial {
        PROTOCOL("A_WF_HTTP_DENIAL_PROTOCOL"),
        DENIED_PORT("A_WF_HTTP_DENIAL_PORT"),
        DENIED_HOST("A_WF_HTTP_DENIAL_HOST"),
        NOT_ALLOWED("A_WF_HTTP_DENIAL_NOT_ALLOWED"),
        NON_PUBLIC_ADDRESS("A_WF_HTTP_DENIAL_NON_PUBLIC_ADDRESS"),
        PUBLIC_ADDRESS("A_WF_HTTP_DENIAL_PUBLIC_ADDRESS");

        private final String infoKey;

        Denial(String infoKey) {
            this.infoKey = infoKey;
        }

        String infoKey() {
            return infoKey;
        }

        /**
         * 返回该拒绝原因的已本地化文案。
         * <p>
         * Returns the localized text of this denial reason.
         * </p>
         */
        public String message(Object... arguments) {
            String[] texts = Arrays.stream(arguments).map(String::valueOf).toArray(String[]::new);
            return SpringUtil.getMessage(infoKey, texts);
        }
    }

    public record AddressDenial(Denial denial, String address) {

        public String message() {
            return denial.message(address);
        }
    }

    private interface HostRule {

        static HostRule of(String entry) {
            String network = entry;
            String prefix = null;
            int slash = entry.indexOf('/');
            if (slash >= 0) {
                network = entry.substring(0, slash);
                prefix = entry.substring(slash + 1);
            }
            String literal = network.startsWith("[") && network.endsWith("]") ? network.substring(1, network.length() - 1) : network;
            if (InetAddresses.isInetAddress(literal)) {
                InetAddress address = InetAddresses.forString(literal);
                int bits = address.getAddress().length * 8;
                return new AddressRule(address, null == prefix ? bits : parsePrefix(prefix, bits), literal);
            }
            require(null == prefix, "a prefix length is only valid for an IP address");
            boolean includeSubdomains = network.startsWith(".");
            String domain = includeSubdomains ? network.substring(1) : network;
            require(!domain.isEmpty() && domain.length() <= MAX_DOMAIN_LENGTH && DOMAIN_PATTERN.matcher(domain).matches(),
                    "not a valid domain, IP address or CIDR block");
            return new DomainRule(domain, includeSubdomains);
        }

        private static int parsePrefix(String prefix, int maxBits) {
            require(!prefix.isEmpty() && prefix.chars().allMatch(Character::isDigit), "invalid prefix length");
            int prefixLength = Integer.parseInt(prefix);
            require(prefixLength <= maxBits, "prefix length must not exceed " + maxBits);
            return prefixLength;
        }

        boolean matchesHost(String host);

        boolean matchesAddress(InetAddress address);

        String toText();
    }

    private record DomainRule(String domain, boolean includeSubdomains) implements HostRule {

        @Override
        public boolean matchesHost(String host) {
            return includeSubdomains ? host.equals(domain) || host.endsWith("." + domain) : host.equals(domain);
        }

        @Override
        public boolean matchesAddress(InetAddress address) {
            return false;
        }

        @Override
        public String toText() {
            return (includeSubdomains ? "." : "") + domain;
        }
    }

    private record AddressRule(InetAddress network, int prefixLength, String literal) implements HostRule {

        @Override
        public boolean matchesHost(String host) {
            return false;
        }

        @Override
        public boolean matchesAddress(InetAddress address) {
            return IPAddressUtil.isInRange(address, network, prefixLength);
        }

        @Override
        public String toText() {
            return prefixLength == network.getAddress().length * 8 ? literal : literal + "/" + prefixLength;
        }
    }
}
