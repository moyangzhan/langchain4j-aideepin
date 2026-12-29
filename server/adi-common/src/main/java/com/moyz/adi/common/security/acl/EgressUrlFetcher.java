package com.moyz.adi.common.security.acl;

import com.moyz.adi.common.enums.ContentTypePrefix;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.commons.io.FileUtils;

import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.net.HttpURLConnection;
import java.net.InetAddress;
import java.net.URI;
import java.net.UnknownHostException;
import java.util.Arrays;
import java.util.Locale;

import static com.moyz.adi.common.enums.ErrorEnum.A_REMOTE_FETCH_BLOCKED;

/**
 * Downloads a url into a target file under an egress policy.
 * The policy is decided for every redirect hop before its connection opens.
 * A refused hop is never fetched.
 * The response media type must start with the prefix the consumer passes in.
 * The type application/octet-stream also passes.
 * The body is capped at 100 MB while streaming into the target file.
 * The verdict resolves the host with the JDK parser, the same parser HttpURLConnection uses.
 * A host is resolved again inside HttpURLConnection, which offers no DNS hook.
 * A narrow re-resolution window remains.
 */
public class EgressUrlFetcher {

    static final int MAX_REDIRECTS = 5;

    private static final String SIZE_LIMIT_KEY = "A_REMOTE_FETCH_SIZE_LIMIT";

    private static final String CONTENT_TYPE_KEY = "A_REMOTE_FETCH_CONTENT_TYPE";

    private static final String REDIRECT_LIMIT_KEY = "A_REMOTE_FETCH_REDIRECT_LIMIT";

    private static final String OCTET_STREAM = "application/octet-stream";

    private static final String LOCATION_HEADER = "Location";

    private static final long MAX_BYTES = 100L * 1024 * 1024;

    private static final int CONNECT_TIMEOUT_MS = 10_000;

    private static final int READ_TIMEOUT_MS = 30_000;

    private static final int BUFFER_SIZE = 8 * 1024;

    /**
     * Downloads the url into the target file under the given egress policy.
     *
     * @throws BaseException A_REMOTE_FETCH_BLOCKED when the policy denies a hop,
     *                       the media type does not match, or the body exceeds the size cap
     * @throws IOException   when the url is invalid, the host cannot be resolved,
     *                       or the connection fails
     */
    public static void fetchTo(String url, File target, ContentTypePrefix contentTypePrefix, EgressAcl acl)
            throws IOException {
        URI uri = toUri(url);
        checkHop(uri, acl);
        for (int hop = 1; ; hop++) {
            HttpURLConnection connection = open(uri);
            int status = connection.getResponseCode();
            if (isRedirect(status)) {
                uri = nextHop(uri, connection.getHeaderField(LOCATION_HEADER), hop, acl);
                connection.disconnect();
                continue;
            }
            if (status < 200 || status >= 300) {
                throw new IOException("unexpected http status " + status + ": " + uri);
            }
            String targetText = toTarget(uri).text();
            checkContentType(connection.getContentType(), contentTypePrefix, targetText);
            try (InputStream in = connection.getInputStream();
                 OutputStream out = new FileOutputStream(target)) {
                copyBody(in, out, targetText);
            } catch (IOException | RuntimeException e) {
                FileUtils.deleteQuietly(target);
                throw e;
            }
            return;
        }
    }

    /**
     * Decides the policy for one hop without opening a connection.
     * A host that is itself an IP address gets its complete verdict here.
     * A domain name additionally gets its resolved addresses judged.
     *
     * @throws IOException when the url has no host or the host cannot be resolved
     */
    static void checkHop(URI uri, EgressAcl acl) throws IOException {
        Target target = toTarget(uri);
        String host = target.host();
        int port = target.port();
        EgressAcl.Denial denial = acl.checkWithoutDns(target.protocol(), host, port);
        if (null != denial) {
            throw blocked(target.text(), denial.message());
        }
        InetAddress[] ips;
        try {
            ips = InetAddress.getAllByName(host);
        } catch (UnknownHostException e) {
            throw new IOException("cannot resolve the host " + host, e);
        }
        denial = acl.checkResolved(host, ips, acl.allowRuleCoversPort(port));
        if (null != denial) {
            throw blocked(target.text(), denial.message());
        }
    }

    /**
     * Builds the next hop from the Location header of a redirect response and decides its policy.
     * A chain that would exceed {@link #MAX_REDIRECTS} hops is refused.
     */
    static URI nextHop(URI current, String location, int hop, EgressAcl acl) throws IOException {
        Target target = toTarget(current);
        if (hop >= MAX_REDIRECTS) {
            throw blocked(target.text(), reason(REDIRECT_LIMIT_KEY, MAX_REDIRECTS));
        }
        if (null == location || location.isBlank()) {
            throw new IOException("redirect without a location header: " + target.text());
        }
        URI next;
        try {
            next = current.resolve(location.trim());
        } catch (IllegalArgumentException e) {
            throw new IOException("invalid redirect location: " + location, e);
        }
        checkHop(next, acl);
        return next;
    }

    /**
     * Checks the response media type against the expected prefix, such as {@code image/}.
     * The type {@code application/octet-stream} passes; a missing header fails.
     */
    static void checkContentType(String headerValue, ContentTypePrefix requiredPrefix, String target) {
        String mediaType = mediaTypeOf(headerValue);
        if (!OCTET_STREAM.equals(mediaType) && !mediaType.startsWith(requiredPrefix.getValue())) {
            throw blocked(target, reason(CONTENT_TYPE_KEY, mediaType, requiredPrefix.getValue() + "*"));
        }
    }

    /**
     * Streams the body into out, refusing one longer than 100 MB.
     */
    static void copyBody(InputStream in, OutputStream out, String target) throws IOException {
        long copied = 0;
        byte[] buffer = new byte[BUFFER_SIZE];
        int read;
        while (-1 != (read = in.read(buffer))) {
            copied += read;
            if (copied > MAX_BYTES) {
                throw blocked(target, reason(SIZE_LIMIT_KEY, humanBytes()));
            }
            out.write(buffer, 0, read);
        }
    }

    private static HttpURLConnection open(URI uri) throws IOException {
        HttpURLConnection connection = (HttpURLConnection) uri.toURL().openConnection();
        connection.setConnectTimeout(CONNECT_TIMEOUT_MS);
        connection.setReadTimeout(READ_TIMEOUT_MS);
        connection.setInstanceFollowRedirects(false);
        return connection;
    }

    private static boolean isRedirect(int status) {
        return 301 == status || 302 == status || 303 == status || 307 == status || 308 == status;
    }

    private static URI toUri(String url) throws IOException {
        try {
            return URI.create(url.trim());
        } catch (IllegalArgumentException e) {
            throw new IOException("invalid url: " + url, e);
        }
    }

    private static BaseException blocked(String target, String reason) {
        return new BaseException(A_REMOTE_FETCH_BLOCKED, target, reason);
    }

    private static String reason(String key, Object... arguments) {
        String[] args = Arrays.stream(arguments).map(String::valueOf).toArray(String[]::new);
        return SpringUtil.getMessage(key, args);
    }

    private static String humanBytes() {
        return MAX_BYTES / (1024 * 1024) + " MB";
    }

    private static String mediaTypeOf(String headerValue) {
        if (null == headerValue) {
            return "";
        }
        return headerValue.split(";")[0].trim().toLowerCase(Locale.ROOT);
    }

    private record Target(String protocol, String host, int port, String text) {
    }

    private static Target toTarget(URI uri) throws IOException {
        String protocol = uri.getScheme();
        String host = uri.getHost();
        if (null == protocol || null == host) {
            throw new IOException("invalid url: " + uri);
        }
        String normalized = protocol.toLowerCase(Locale.ROOT);
        int port = uri.getPort();
        String text = normalized + "://" + host + (-1 == port ? "" : ":" + port);
        return new Target(normalized, host, port, text);
    }
}
