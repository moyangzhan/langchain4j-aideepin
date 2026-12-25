package com.moyz.adi.common.util;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.net.InetAddress;
import java.net.UnknownHostException;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * 公网地址判定的规则表：IPv4 与 IPv6 的非公网网段及其边界、IPv4 映射与 NAT64 内嵌地址、CIDR 的前缀边界；
 * 以及 host 解析器与 JDK 解析规则的对齐表。
 * <p>
 * Rule table of public address classification: the non-public blocks of IPv4 and IPv6 with their
 * boundaries, IPv4-mapped and NAT64-embedded addresses, and the prefix boundaries of CIDR ranges;
 * plus the table pinning the host parser to the JDK's parsing rules.
 * </p>
 */
class IPAddressUtilTest {

    @ParameterizedTest
    @ValueSource(strings = {"0.0.0.0", "0.1.2.3", "10.0.0.1", "10.255.255.255", "100.64.0.1", "100.100.100.200",
            "100.127.255.254", "127.0.0.1", "127.255.255.254", "169.254.169.254", "172.16.0.1", "172.31.255.254",
            "192.0.0.1", "192.0.0.254", "192.168.1.1", "198.18.0.1", "198.19.255.255", "224.0.0.1",
            "239.255.255.255", "240.0.0.1", "255.255.255.255"})
    void nonPublicIpv4IsRecognized(String address) throws UnknownHostException {
        assertTrue(IPAddressUtil.isNonPublicIp(ip(address)));
    }

    @ParameterizedTest
    @ValueSource(strings = {"1.1.1.1", "8.8.8.8", "9.255.255.255", "11.0.0.1", "100.63.255.255", "100.128.0.1",
            "126.255.255.255", "128.0.0.1", "169.253.255.255", "169.255.0.1", "172.15.255.255", "172.32.0.1",
            "192.0.1.1", "192.167.0.1", "192.169.0.1", "198.17.0.1", "198.20.0.1", "223.255.255.255"})
    void publicIpv4IsRecognized(String address) throws UnknownHostException {
        assertFalse(IPAddressUtil.isNonPublicIp(ip(address)));
    }

    @ParameterizedTest
    @ValueSource(strings = {"::", "::1", "::1:1", "100::1", "64:ff9b::c0a8:101", "::ffff:10.0.0.1", "fc00::1",
            "fdff::1", "fe80::1", "febf::1", "ff00::1", "ffff::1"})
    void nonPublicIpv6IsRecognized(String address) throws UnknownHostException {
        assertTrue(IPAddressUtil.isNonPublicIp(ip(address)));
    }

    @ParameterizedTest
    @ValueSource(strings = {"2001:4860:4860::8888", "2606:4700::1111", "64:ff9b::808:808", "::ffff:8.8.8.8",
            "2::1", "101::1", "fbff::1", "fec0::1"})
    void publicIpv6IsRecognized(String address) throws UnknownHostException {
        assertFalse(IPAddressUtil.isNonPublicIp(ip(address)));
    }

    @Test
    void rangeMembershipFollowsThePrefixBoundary() throws UnknownHostException {
        assertTrue(IPAddressUtil.isInRange(ip("10.1.2.3"), ip("10.0.0.0"), 8));
        assertFalse(IPAddressUtil.isInRange(ip("11.0.0.1"), ip("10.0.0.0"), 8));

        assertTrue(IPAddressUtil.isInRange(ip("172.16.0.1"), ip("172.16.0.0"), 12));
        assertTrue(IPAddressUtil.isInRange(ip("172.31.255.254"), ip("172.16.0.0"), 12));
        assertFalse(IPAddressUtil.isInRange(ip("172.15.255.255"), ip("172.16.0.0"), 12));
        assertFalse(IPAddressUtil.isInRange(ip("172.32.0.1"), ip("172.16.0.0"), 12));

        assertTrue(IPAddressUtil.isInRange(ip("100.64.0.1"), ip("100.64.0.0"), 10));
        assertTrue(IPAddressUtil.isInRange(ip("100.127.255.254"), ip("100.64.0.0"), 10));
        assertFalse(IPAddressUtil.isInRange(ip("100.63.255.255"), ip("100.64.0.0"), 10));
        assertFalse(IPAddressUtil.isInRange(ip("100.128.0.1"), ip("100.64.0.0"), 10));

        assertTrue(IPAddressUtil.isInRange(ip("10.0.0.1"), ip("10.0.0.1"), 32));
        assertFalse(IPAddressUtil.isInRange(ip("10.0.0.2"), ip("10.0.0.1"), 32));
        assertTrue(IPAddressUtil.isInRange(ip("203.0.113.9"), ip("0.0.0.0"), 0));
    }

    @Test
    void rangeMembershipWorksForIpv6() throws UnknownHostException {
        assertTrue(IPAddressUtil.isInRange(ip("fd12:3456::1"), ip("fc00::"), 7));
        assertFalse(IPAddressUtil.isInRange(ip("fbff::1"), ip("fc00::"), 7));

        assertTrue(IPAddressUtil.isInRange(ip("fe80::1"), ip("fe80::"), 10));
        assertTrue(IPAddressUtil.isInRange(ip("febf::1"), ip("fe80::"), 10));
        assertFalse(IPAddressUtil.isInRange(ip("fec0::1"), ip("fe80::"), 10));

        assertTrue(IPAddressUtil.isInRange(ip("2001:db8::1"), ip("2001:db8::"), 64));
        assertFalse(IPAddressUtil.isInRange(ip("2001:db9::1"), ip("2001:db8::"), 64));
    }

    @Test
    void embeddedIpv4IsComparedWithIpv4Ranges() throws UnknownHostException {
        assertTrue(IPAddressUtil.isInRange(ip("64:ff9b::c0a8:101"), ip("192.168.0.0"), 16));
        assertFalse(IPAddressUtil.isInRange(ip("64:ff9b::808:808"), ip("192.168.0.0"), 16));
        assertTrue(IPAddressUtil.isInRange(ip("::ffff:10.1.2.3"), ip("10.0.0.0"), 8));
        assertTrue(IPAddressUtil.isInRange(ip("64:ff9b::c0a8:101"), ip("64:ff9b::"), 96));
        assertFalse(IPAddressUtil.isInRange(ip("2001:db8::1"), ip("64:ff9b::"), 96));
    }

    @Test
    void rangeMembershipRequiresTheSameFamilyAndAValidPrefix() throws UnknownHostException {
        assertFalse(IPAddressUtil.isInRange(ip("2001:db8::1"), ip("10.0.0.0"), 8));
        assertFalse(IPAddressUtil.isInRange(ip("10.0.0.1"), ip("fc00::"), 7));
        assertFalse(IPAddressUtil.isInRange(ip("10.0.0.1"), ip("10.0.0.0"), 33));
        assertFalse(IPAddressUtil.isInRange(ip("10.0.0.1"), ip("10.0.0.0"), -1));
        assertFalse(IPAddressUtil.isInRange(ip("2001:db8::1"), ip("2001:db8::"), 129));
    }

    /**
     * Every spelling the host parser accepts must parse to the same address in the JDK,
     * because JavaMail and HttpClient connect through the JDK parser.
     * If a JDK upgrade changes how a spelling is parsed,
     * this table fails instead of drifting silently.
     * Every spelling is an address in text form, so no DNS query is made.
     * The reverse direction is fail-safe at run time and left unpinned.
     */
    @ParameterizedTest
    @ValueSource(strings = {
            "10.0.0.5", "0177.0.0.1", "127.1", "10.1", "192.168.1", "1.2.3", "010",
            "127.000.000.001", "2130706433", "3232235777", "4294967295",
            "[::1]", "::1", "::ffff:127.0.0.1", "fd00::1"})
    void theJdkParsesAcceptedSpellingsToTheSameAddress(String spelling) throws UnknownHostException {
        InetAddress address = IPAddressUtil.toInetAddress(spelling);
        assertNotNull(address, spelling);
        assertEquals(InetAddress.getAllByName(spelling)[0].getHostAddress(), address.getHostAddress(), spelling);
    }

    private static InetAddress ip(String address) throws UnknownHostException {
        return InetAddress.getByName(address);
    }
}
