package com.moyz.adi.common.security.acl;

import com.google.common.net.InetAddresses;

import java.net.InetAddress;
import java.util.regex.Pattern;

/**
 * One acl_allow_hosts or acl_deny_hosts entry; matches by domain or by IP, never both.
 */
interface HostRule {

    static HostRule of(String entry) {
        String network = entry;
        String prefix = null;
        int slash = entry.indexOf('/');
        if (slash >= 0) {
            network = entry.substring(0, slash);
            prefix = entry.substring(slash + 1);
        }
        String ipText = network.startsWith("[") && network.endsWith("]") ? network.substring(1, network.length() - 1) : network;
        if (InetAddresses.isInetAddress(ipText)) {
            InetAddress address = InetAddresses.forString(ipText);
            int bits = address.getAddress().length * 8;
            return new IpRule(address, null == prefix ? bits : parsePrefix(prefix, bits), ipText);
        }
        require(null == prefix, "a prefix length is only valid for an IP address");
        boolean includeSubdomains = network.startsWith(".");
        String domain = includeSubdomains ? network.substring(1) : network;
        require(!domain.isEmpty() && domain.length() <= MAX_DOMAIN_LENGTH && DOMAIN_PATTERN.matcher(domain).matches(),
                "not a valid domain, IP address or CIDR block");
        return new DomainRule(domain, includeSubdomains);
    }

    boolean matchesDomain(String host);

    boolean matchesIp(InetAddress ip);

    String toText();

    private static int parsePrefix(String prefix, int maxBits) {
        require(!prefix.isEmpty() && prefix.chars().allMatch(Character::isDigit), "invalid prefix length");
        int prefixLength = Integer.parseInt(prefix);
        require(prefixLength <= maxBits, "prefix length must not exceed " + maxBits);
        return prefixLength;
    }

    private static void require(boolean condition, String detail) {
        if (!condition) {
            throw new IllegalArgumentException(detail);
        }
    }

    static final int MAX_DOMAIN_LENGTH = 253;

    static final Pattern DOMAIN_PATTERN = Pattern.compile(
            "^(?:[a-z0-9_](?:[a-z0-9_-]{0,61}[a-z0-9_])?\\.)*[a-z0-9_](?:[a-z0-9_-]{0,61}[a-z0-9_])?$");
}
