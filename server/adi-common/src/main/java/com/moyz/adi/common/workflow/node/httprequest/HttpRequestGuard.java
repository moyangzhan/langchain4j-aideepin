package com.moyz.adi.common.workflow.node.httprequest;

import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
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
 * HTTP 请求节点的出站守卫：发请求前和每一跳重定向前做目标检查，在域名解析处按实际 IP 做地址检查。
 * 一个实例只服务一次请求执行。
 * <p>
 * Guards the outbound requests of the HTTP request node: every target is checked before the
 * request goes out and again before each redirect hop, and resolved IPs are checked inside DNS
 * resolution. One instance serves exactly one request execution.
 * </p>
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
     * 保存工作流时的静态检查：按 URL 字面量判定协议、端口、拒绝主机，主机是 IP 字面量时还判定地址层面。
     * 域名要到运行时解析后才判定。这里放行不代表运行时不会被拒绝；URL 无法解析时不做判定。
     * <p>
     * Static check run when a workflow is saved: judges the protocol, port and deny hosts from the
     * URL literal, plus the address-level rules when the host is an IP literal. Host names are only
     * judged at run time, after resolution. Passing here does not guarantee the run will be
     * allowed, and a URL that cannot be parsed is not judged at all.
     * </p>
     *
     * @return 会被拒绝时返回目标和原因，否则 null / the target and its reason when it will be refused, otherwise null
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
        HttpRequestAcl.Denial denial = acl.checkTarget(target.protocol(), target.host(), target.port());
        if (null != denial) {
            return new RefusedTarget(target.text(), target.reason(denial));
        }
        HttpRequestAcl.AddressDenial addressDenial = acl.checkLiteralAddress(target.host(), target.port());
        return null == addressDenial ? null : new RefusedTarget(target.text(), addressDenial.message());
    }

    /**
     * 发请求前检查目标，并记下允许列表规则是否覆盖其端口；没有协议的 URL 返回 null，
     * HttpClient 对这类 URL 不会建立连接。
     * <p>
     * Checks the target before the request goes out and remembers whether the allow-list rule
     * covers its port; a URL without a protocol returns null, since HttpClient opens no connection
     * for such URLs.
     * </p>
     */
    HttpRequestAcl.Denial checkTarget(URI uri) {
        Target target = toTarget(uri);
        if (null == target) {
            return null;
        }
        currentTarget = target;
        allowRuleCoversPort = acl.allowRuleCoversPort(target.port());
        return acl.checkTarget(target.protocol(), target.host(), target.port());
    }

    /**
     * 返回最近一次检查的目标，即当前这一跳。
     * <p>
     * Returns the most recently checked target, i.e. the current hop.
     * </p>
     */
    Target currentTarget() {
        return currentTarget;
    }

    /**
     * 返回当前这一跳被目标层面规则拒绝时的异常，协议和端口拒绝的原因带上各自的值。
     * <p>
     * Returns the exception for the current hop when it is denied by a target-level rule; the
     * reasons for protocol and port denials include the offending value.
     * </p>
     */
    BaseException blocked(HttpRequestAcl.Denial denial) {
        return blocked(currentTarget.reason(denial));
    }

    /**
     * 返回当前这一跳按解析出的地址被拒绝时的异常。
     * <p>
     * Returns the exception for the current hop when it is denied on its resolved addresses.
     * </p>
     */
    BaseException blocked(HttpRequestAcl.AddressDenial denial) {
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
     * 解析目标；带下划线的主机名等写法无法被 URI 解析出主机，与 HttpClient 一致地改从 authority 取。
     * <p>
     * Resolves the target. Some spellings, such as host names containing an underscore, cannot be
     * parsed by URI, so the host is read from the authority the same way HttpClient does.
     * </p>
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
            InetAddress[] addresses = SystemDefaultDnsResolver.INSTANCE.resolve(host);
            HttpRequestAcl.AddressDenial denial = acl.checkAddress(host, addresses, allowRuleCoversPort);
            if (null != denial) {
                throw new BlockedAddressException(host, denial);
            }
            return addresses;
        }
    }

    /**
     * 重定向策略：每一跳的目标都要重新检查，Location 的解析结果不能超出访问控制。
     * <p>
     * Redirect strategy: every hop's target is checked again, so a resolved Location never
     * escapes the access control.
     * </p>
     */
    private final class GuardedRedirectStrategy extends DefaultRedirectStrategy {

        @Override
        public URI getLocationURI(HttpRequest request, HttpResponse response, HttpContext context) throws ProtocolException {
            URI location = super.getLocationURI(request, response, context);
            HttpRequestAcl.Denial denial = checkTarget(location);
            if (null != denial) {
                throw new BlockedRedirectException(denial);
            }
            return location;
        }
    }

    record Target(String protocol, String host, int port, String text) {

        String reason(HttpRequestAcl.Denial denial) {
            return switch (denial) {
                case PROTOCOL -> denial.message(protocol);
                case DENIED_PORT -> denial.message(port);
                default -> denial.message();
            };
        }
    }

    /**
     * 保存时检查的结论：会被拒绝的目标与原因。
     * <p>
     * Verdict of the save-time check: the target that will be refused and the reason.
     * </p>
     */
    public record RefusedTarget(String target, String reason) {
    }

    static final class BlockedAddressException extends UnknownHostException {

        @Serial
        private static final long serialVersionUID = 1L;

        private final transient HttpRequestAcl.AddressDenial denial;

        BlockedAddressException(String host, HttpRequestAcl.AddressDenial denial) {
            super("blocked " + host + ": " + denial.denial());
            this.denial = denial;
        }

        HttpRequestAcl.AddressDenial denial() {
            return denial;
        }
    }

    static final class BlockedRedirectException extends RuntimeException {

        @Serial
        private static final long serialVersionUID = 1L;

        private final transient HttpRequestAcl.Denial denial;

        BlockedRedirectException(HttpRequestAcl.Denial denial) {
            super("blocked redirect: " + denial);
            this.denial = denial;
        }

        HttpRequestAcl.Denial denial() {
            return denial;
        }
    }
}
