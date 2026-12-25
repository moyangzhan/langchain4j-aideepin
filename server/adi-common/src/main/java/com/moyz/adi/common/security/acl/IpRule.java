package com.moyz.adi.common.security.acl;

import com.moyz.adi.common.util.IPAddressUtil;

import java.net.InetAddress;

record IpRule(InetAddress network, int prefixLength, String ipText) implements HostRule {

    @Override
    public boolean matchesDomain(String host) {
        return false;
    }

    @Override
    public boolean matchesIp(InetAddress ip) {
        return IPAddressUtil.isInRange(ip, network, prefixLength);
    }

    @Override
    public String toText() {
        return prefixLength == network.getAddress().length * 8 ? ipText : ipText + "/" + prefixLength;
    }
}
