package com.moyz.adi.common.security.acl;

import java.net.InetAddress;

record DomainRule(String domain, boolean includeSubdomains) implements HostRule {

    @Override
    public boolean matchesDomain(String host) {
        return includeSubdomains ? host.equals(domain) || host.endsWith("." + domain) : host.equals(domain);
    }

    @Override
    public boolean matchesIp(InetAddress ip) {
        return false;
    }

    @Override
    public String toText() {
        return (includeSubdomains ? "." : "") + domain;
    }
}
