package com.moyz.adi.common.workflow.node.httprequest;

import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.security.acl.EgressAcl;
import org.apache.http.HttpRequest;
import org.apache.http.HttpResponse;
import org.apache.http.ProtocolException;
import org.apache.http.client.RedirectStrategy;
import org.apache.http.conn.DnsResolver;
import org.apache.http.impl.client.DefaultRedirectStrategy;
import org.apache.http.impl.conn.SystemDefaultDnsResolver;
import org.apache.http.protocol.HttpContext;

import java.io.Serial;
import java.net.InetAddress;
import java.net.URI;
import java.net.UnknownHostException;
import java.util.Locale;

/**
 * Guards the outbound requests of the HTTP request node.
 * Every target is checked before the request goes out and again before each redirect hop;
 * resolved IPs are checked inside DNS resolution.
 * One instance serves exactly one request execution.
 */
public final class HttpRequestGuard {

    private final HttpRequestAcl acl;

    private final DnsResolver resolver = new GuardedResolver();

    private final RedirectStrategy redirectStrategy = new GuardedRedirectStrategy();

    private boolean allowRuleCoversPort = true;

    private Target currentTarget;

    HttpRequestGuard(HttpRequestAcl acl) {
        this.acl = acl;
    }

    /**
     * Static check run when a workflow is saved.
     * Checks the URL against every rule decidable without a name-service lookup;
     * when the host is itself an IP address, the decision is complete here.
     * For host names, the IP rules are checked at run time, after resolution.
     * Never blocks the save, and skips a URL that is empty or cannot be parsed.
     * Passing here does not guarantee the run will be allowed.
     *
     * @return the target and its reason when it will be refused, otherwise null
     */
    public static RefusedTarget checkOnSave(HttpRequestAcl acl, String url) {
        if (null == url || url.isBlank()) {
            return null;
        }
        Target target;
        try {
            target = toTarget(URI.create(url));
        } catch (IllegalArgumentException e) {
            return null;
        }
        if (null == target) {
            return null;
        }
        EgressAcl.Denial denial = acl.checkWithoutDns(target.protocol(), target.host(), target.port());
        return null == denial ? null : new RefusedTarget(target.text(), denial.message());
    }

    /**
     * Checks the target before the request goes out
     * and records whether the allow-list rule covers its port.
     * A URL without a protocol returns null, since HttpClient opens no connection for such URLs.
     */
    EgressAcl.Denial checkTarget(URI uri) {
        Target target = toTarget(uri);
        if (null == target) {
            return null;
        }
        currentTarget = target;
        allowRuleCoversPort = acl.allowRuleCoversPort(target.port());
        return acl.checkWithoutDns(target.protocol(), target.host(), target.port());
    }

    /**
     * Returns the most recently checked target, i.e. the current hop.
     */
    Target currentTarget() {
        return currentTarget;
    }

    /**
     * Returns the exception for the current hop when the egress policy denies it.
     */
    BaseException blocked(EgressAcl.Denial denial) {
        return blocked(denial.message());
    }

    private BaseException blocked(String reason) {
        return new BaseException(ErrorEnum.A_WF_HTTP_TARGET_BLOCKED, currentTarget.text(), reason);
    }

    DnsResolver dnsResolver() {
        return resolver;
    }

    RedirectStrategy redirectStrategy() {
        return redirectStrategy;
    }

    /**
     * Resolves the target.
     * Some spellings, such as host names containing an underscore, cannot be parsed by URI;
     * the host is read from the authority the same way HttpClient does.
     */
    private static Target toTarget(URI uri) {
        String protocol = uri.getScheme();
        if (null == protocol) {
            return null;
        }
        String host = uri.getHost();
        int port = uri.getPort();
        if (null == host) {
            String authority = uri.getRawAuthority();
            host = "";
            if (null != authority) {
                String hostAndPort = authority.substring(authority.lastIndexOf('@') + 1);
                int separator = hostAndPort.startsWith("[") ? hostAndPort.indexOf(']') + 1 : -1;
                int colon = hostAndPort.indexOf(':', separator);
                if (colon >= 0) {
                    host = hostAndPort.substring(0, colon);
                    port = toPort(hostAndPort.substring(colon + 1));
                } else {
                    host = hostAndPort;
                }
            }
        }
        String normalizedProtocol = protocol.toLowerCase(Locale.ROOT);
        String text = normalizedProtocol + "://" + host + (-1 == port ? "" : ":" + port);
        return new Target(normalizedProtocol, host, port, text);
    }

    private static int toPort(String value) {
        if (value.isEmpty() || value.length() > 5 || !value.chars().allMatch(Character::isDigit)) {
            return -1;
        }
        return Integer.parseInt(value);
    }

    private final class GuardedResolver implements DnsResolver {

        @Override
        public InetAddress[] resolve(String host) throws UnknownHostException {
            InetAddress[] ips = SystemDefaultDnsResolver.INSTANCE.resolve(host);
            EgressAcl.Denial denial = acl.checkResolved(host, ips, allowRuleCoversPort);
            if (null != denial) {
                throw new BlockedIpException(host, denial);
            }
            return ips;
        }
    }

    /**
     * Redirect strategy: every hop's target is checked again,
     * so a resolved Location never escapes the access control.
     */
    private final class GuardedRedirectStrategy extends DefaultRedirectStrategy {

        @Override
        public URI getLocationURI(HttpRequest request, HttpResponse response, HttpContext context) throws ProtocolException {
            URI location = super.getLocationURI(request, response, context);
            EgressAcl.Denial denial = checkTarget(location);
            if (null != denial) {
                throw new BlockedRedirectException(denial);
            }
            return location;
        }
    }

    record Target(String protocol, String host, int port, String text) {
    }

    /**
     * Verdict of the save-time check: the target that will be refused and the reason.
     */
    public record RefusedTarget(String target, String reason) {
    }

    static final class BlockedIpException extends UnknownHostException {

        @Serial
        private static final long serialVersionUID = 1L;

        private final transient EgressAcl.Denial denial;

        BlockedIpException(String host, EgressAcl.Denial denial) {
            super("blocked " + host + ": " + denial.kind());
            this.denial = denial;
        }

        EgressAcl.Denial denial() {
            return denial;
        }
    }

    static final class BlockedRedirectException extends RuntimeException {

        @Serial
        private static final long serialVersionUID = 1L;

        private final transient EgressAcl.Denial denial;

        BlockedRedirectException(EgressAcl.Denial denial) {
            super("blocked redirect: " + denial.kind());
            this.denial = denial;
        }

        EgressAcl.Denial denial() {
            return denial;
        }
    }
}
