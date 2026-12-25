package com.moyz.adi.common.security.acl;

import com.moyz.adi.common.util.IPAddressUtil;

import java.net.InetAddress;

/**
 * The request-scope policy of the egress ACL: which IPs a target may connect to.
 */
public enum EgressAclScope {
    ALL, PUBLIC, PRIVATE, NONE;

    /**
     * Parses the scope from its acl_request_scope value, case-insensitive.
     * Throws IllegalArgumentException for an unknown value.
     */
    public static EgressAclScope of(String value) {
        for (EgressAclScope scope : values()) {
            if (scope.name().equalsIgnoreCase(value)) {
                return scope;
            }
        }
        throw new IllegalArgumentException(EgressAcl.SCOPE_KEY + " must be one of all, public, private, none");
    }

    /**
     * Returns the denial for the given IPs under this scope, or null when they are allowed.
     */
    public EgressAcl.Denial rejects(InetAddress[] ips) {
        if (this == ALL) {
            return null;
        }
        if (null == ips || 0 == ips.length) {
            return new EgressAcl.Denial(EgressAclDenial.NOT_ALLOWED, "");
        }
        for (InetAddress ip : ips) {
            if (this == NONE) {
                return new EgressAcl.Denial(EgressAclDenial.NOT_ALLOWED, ip.getHostAddress());
            }
            boolean nonPublic = IPAddressUtil.isNonPublicIp(ip);
            if (this == PUBLIC && nonPublic) {
                return new EgressAcl.Denial(EgressAclDenial.NON_PUBLIC_IP, ip.getHostAddress());
            }
            if (this == PRIVATE && !nonPublic) {
                return new EgressAcl.Denial(EgressAclDenial.PUBLIC_IP, ip.getHostAddress());
            }
        }
        return null;
    }
}
