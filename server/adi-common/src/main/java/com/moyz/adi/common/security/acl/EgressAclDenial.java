package com.moyz.adi.common.security.acl;

import com.moyz.adi.common.util.SpringUtil;

import java.util.Arrays;

public enum EgressAclDenial {
    PROTOCOL("A_WF_EGRESS_DENIAL_PROTOCOL"),
    DENIED_PORT("A_WF_EGRESS_DENIAL_PORT"),
    DENIED_HOST("A_WF_EGRESS_DENIAL_HOST"),
    NOT_ALLOWED("A_WF_EGRESS_DENIAL_NOT_ALLOWED"),
    NON_PUBLIC_IP("A_WF_EGRESS_DENIAL_NON_PUBLIC_IP"),
    PUBLIC_IP("A_WF_EGRESS_DENIAL_PUBLIC_IP");

    private final String infoKey;

    EgressAclDenial(String infoKey) {
        this.infoKey = infoKey;
    }

    public String infoKey() {
        return infoKey;
    }

    /**
     * Returns the localized text of this denial reason.
     */
    public String message(Object... arguments) {
        String[] texts = Arrays.stream(arguments).map(String::valueOf).toArray(String[]::new);
        return SpringUtil.getMessage(infoKey, texts);
    }
}
