package com.moyz.adi.common.util;

import com.google.common.net.InetAddresses;
import jakarta.servlet.http.HttpServletRequest;

import java.net.InetAddress;
import java.net.UnknownHostException;
import java.util.Arrays;
import java.util.List;

public class IPAddressUtil {

    private static final int IPV4_BYTES = 4;

    private static final int EMBEDDED_IPV4_OFFSET = 12;

    private static final byte[] IPV4_MAPPED_PREFIX = {0, 0, 0, 0, 0, 0, 0, 0, 0, 0, (byte) 0xFF, (byte) 0xFF};

    private static final byte[] NAT64_PREFIX = {0x00, 0x64, (byte) 0xFF, (byte) 0x9B, 0, 0, 0, 0, 0, 0, 0, 0};

    private static final List<AddressRange> NON_PUBLIC_IPV4 = List.of(
            AddressRange.of("0.0.0.0", 8),
            AddressRange.of("10.0.0.0", 8),
            AddressRange.of("100.64.0.0", 10),
            AddressRange.of("127.0.0.0", 8),
            AddressRange.of("169.254.0.0", 16),
            AddressRange.of("172.16.0.0", 12),
            AddressRange.of("192.0.0.0", 24),
            AddressRange.of("192.168.0.0", 16),
            AddressRange.of("198.18.0.0", 15),
            AddressRange.of("224.0.0.0", 4),
            AddressRange.of("240.0.0.0", 4));

    private static final List<AddressRange> NON_PUBLIC_IPV6 = List.of(
            AddressRange.of("::", 96),
            AddressRange.of("100::", 64),
            AddressRange.of("fc00::", 7),
            AddressRange.of("fe80::", 10),
            AddressRange.of("ff00::", 8));

    private IPAddressUtil(){}

    public static String getClientIpAddress(HttpServletRequest request) {
        String ip = null;
//X-Forwarded-For: Squid server proxy
        //X-Forwarded-For：Squid 服务代理
        String ipAddresses = request.getHeader("X-Forwarded-For");
//Proxy-Client-IP: Apache server proxy
        //Proxy-Client-IP：apache 服务代理
        if (ipAddresses == null || ipAddresses.length() == 0 || "unknown".equalsIgnoreCase(ipAddresses)) {
            ipAddresses = request.getHeader("Proxy-Client-IP");
        }
//WL-Proxy-Client-IP: WebLogic server proxy
        //WL-Proxy-Client-IP：weblogic 服务代理
        if (ipAddresses == null || ipAddresses.length() == 0 || "unknown".equalsIgnoreCase(ipAddresses)) {
            ipAddresses = request.getHeader("WL-Proxy-Client-IP");
        }
//HTTP_CLIENT_IP: some proxy servers
        //HTTP_CLIENT_IP：有些代理服务器
        if (ipAddresses == null || ipAddresses.length() == 0 || "unknown".equalsIgnoreCase(ipAddresses)) {
            ipAddresses = request.getHeader("HTTP_CLIENT_IP");
        }
//X-Real-IP: Nginx server proxy
        //X-Real-IP：nginx服务代理
        if (ipAddresses == null || ipAddresses.length() == 0 || "unknown".equalsIgnoreCase(ipAddresses)) {
            ipAddresses = request.getHeader("X-Real-IP");
        }
        //有些网络通过多层代理，那么获取到的ip就会有多个，一般都是通过逗号（,）分割开来，并且第一个ip为客户端的真实IP
        if (ipAddresses != null && ipAddresses.length() != 0) {
            ip = ipAddresses.split(",")[0];
        }
        //还是不能获取到，最后再通过request.getRemoteAddr();获取
        if (ip == null || ip.length() == 0 || "unknown".equalsIgnoreCase(ipAddresses)) {
            ip = request.getRemoteAddr();
        }
        return ip;
    }

    /**
     * 判断是否为非公网地址，覆盖本机、回环、内网、链路本地、运营商级 NAT、组播和保留网段。
     * <p>
     * Returns whether the address is not publicly routable, covering this host, loopback, private
     * networks, link-local, carrier-grade NAT, multicast and reserved ranges. IPv4-mapped and
     * NAT64-embedded IPv6 addresses are classified by the IPv4 address they carry.
     * </p>
     */
    public static boolean isNonPublicIp(InetAddress ip) {
        byte[] bytes = toComparable(ip.getAddress());
        return matchesAny(bytes, bytes.length == IPV4_BYTES ? NON_PUBLIC_IPV4 : NON_PUBLIC_IPV6);
    }

    /**
     * 判断地址是否落在指定 CIDR 网段内，要求两者为同一地址族，前缀长度越界时返回 false；
     * NAT64 内嵌地址与 IPv4 网段比较时按其内嵌的 IPv4 地址计算。
     * <p>
     * Returns whether the address falls inside the CIDR block. Both must be of the same address
     * family and an out-of-range prefix length returns false; against an IPv4 block, a
     * NAT64-embedded address is matched by the IPv4 address it carries.
     * </p>
     */
    public static boolean isInRange(InetAddress address, InetAddress network, int prefixLength) {
        byte[] rawAddress = address.getAddress();
        byte[] networkBytes = network.getAddress();
        byte[] addressBytes = rawAddress.length == networkBytes.length ? rawAddress : toComparable(rawAddress);
        if (addressBytes.length != networkBytes.length || prefixLength < 0 || prefixLength > addressBytes.length * 8) {
            return false;
        }
        return new AddressRange(networkBytes, prefixLength).contains(addressBytes);
    }

    /**
     * Parses an IP address in ipString form: standard IPv4/IPv6 as well as the abbreviated and
     * integer forms the JDK accepts, such as {@code 127.1} and {@code 2130706433}. These
     * spellings resolve to private IPs at run time, so they are judged here as well.
     * The rules mirror the JDK parser without calling it; the parity test keeps the mirror aligned.
     *
     * @param ipString the host to parse; null or a name yields null
     */
    public static InetAddress toInetAddress(String ipString) {
        if (null == ipString) {
            return null;
        }
        String ipText = ipString.startsWith("[") && ipString.endsWith("]") ? ipString.substring(1, ipString.length() - 1) : ipString;
        if (InetAddresses.isInetAddress(ipText)) {
            return InetAddresses.forString(ipText);
        }
        long value = ipv4Value(ipText);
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
     * Converts the 1-to-4 decimal parts into an IPv4 value by the JDK's rules: only the last part
     * may fill the remaining bits, so {@code 127.1} becomes {@code 127.0.0.1}; returns -1 for
     * anything that is not purely decimal.
     */
    private static long ipv4Value(String ipString) {
        if (ipString.isEmpty()) {
            return -1;
        }
        String[] parts = ipString.split("[.]", -1);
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

    private static boolean matchesAny(byte[] address, List<AddressRange> ranges) {
        return ranges.stream().anyMatch(range -> range.contains(address));
    }

    private static byte[] toComparable(byte[] address) {
        if (address.length == 16 && (hasPrefix(address, IPV4_MAPPED_PREFIX) || hasPrefix(address, NAT64_PREFIX))) {
            return Arrays.copyOfRange(address, EMBEDDED_IPV4_OFFSET, address.length);
        }
        return address;
    }

    private static boolean hasPrefix(byte[] address, byte[] prefix) {
        return Arrays.equals(address, 0, prefix.length, prefix, 0, prefix.length);
    }

    private record AddressRange(byte[] network, int prefixLength) {

        static AddressRange of(String network, int prefixLength) {
            return new AddressRange(toComparable(InetAddresses.forString(network).getAddress()), prefixLength);
        }

        boolean contains(byte[] address) {
            if (address.length != network.length) {
                return false;
            }
            int wholeBytes = prefixLength / 8;
            int remainingBits = prefixLength % 8;
            for (int i = 0; i < wholeBytes; i++) {
                if (address[i] != network[i]) {
                    return false;
                }
            }
            if (remainingBits == 0) {
                return true;
            }
            int mask = 0xFF << (8 - remainingBits);
            return (address[wholeBytes] & mask) == (network[wholeBytes] & mask);
        }
    }
}
