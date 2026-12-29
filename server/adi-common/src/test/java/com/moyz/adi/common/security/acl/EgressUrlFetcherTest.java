package com.moyz.adi.common.security.acl;

import com.moyz.adi.common.enums.ContentTypePrefix;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.commons.lang3.StringUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.MessageSource;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.context.support.StaticMessageSource;
import org.springframework.test.util.ReflectionTestUtils;
import tools.jackson.databind.node.ObjectNode;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.io.OutputStream;
import java.io.Reader;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;
import java.util.Properties;
import java.util.regex.Pattern;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Rule table for the guarded URL fetch.
 * Private addresses are denied before any connection; public ones pass.
 * Redirect hops are rechecked with a hop limit; the body is capped while streaming.
 * The media type is matched against the prefix the consumer passes in.
 */
class EgressUrlFetcherTest {

    private static final String PUBLIC_TARGET = "http://93.184.216.34/a.png";

    private static final Pattern PLACEHOLDER = Pattern.compile("\\{\\d}");

    private GenericApplicationContext context;

    @BeforeEach
    void setup() {
        StaticMessageSource messages = new StaticMessageSource();
        messages.setUseCodeAsDefaultMessage(true);
        define(messages, "A_REMOTE_FETCH_BLOCKED", "fetch {0} blocked: {1}");
        define(messages, "A_REMOTE_FETCH_SIZE_LIMIT", "size over {0}");
        define(messages, "A_REMOTE_FETCH_CONTENT_TYPE", "type \"{0}\" not {1}");
        define(messages, "A_REMOTE_FETCH_REDIRECT_LIMIT", "over {0} hops");
        define(messages, "A_WF_EGRESS_DENIAL_PROTOCOL", "protocol {0}");
        define(messages, "A_WF_EGRESS_DENIAL_PORT", "port {0}");
        define(messages, "A_WF_EGRESS_DENIAL_HOST", "host denied");
        define(messages, "A_WF_EGRESS_DENIAL_NOT_ALLOWED", "not on the allow list");
        define(messages, "A_WF_EGRESS_DENIAL_NON_PUBLIC_IP", "non-public {0}");
        define(messages, "A_WF_EGRESS_DENIAL_PUBLIC_IP", "public {0}");
        context = new GenericApplicationContext();
        context.registerBean("messageSource", MessageSource.class, () -> messages);
        context.refresh();
        new SpringUtil().setApplicationContext(context);
    }

    @AfterEach
    void cleanup() {
        context.close();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void literalPrivateAddressesAreDeniedBeforeAnyConnection() {
        for (String url : List.of("http://169.254.169.254/x.png", "http://10.0.0.5/a.png",
                "http://127.0.0.1/a.png", "http://192.168.1.10/a.png", "http://[::1]/a.png")) {
            BaseException error = assertThrows(BaseException.class,
                    () -> checkHop(url, defaultAcl()));
            assertEquals(ErrorEnum.A_REMOTE_FETCH_BLOCKED.getCode(), error.getCode());
        }
    }

    @Test
    void publicLiteralAddressesPassTheCheck() throws IOException {
        checkHop(PUBLIC_TARGET, defaultAcl());
        checkHop("https://8.8.8.8:443/a.png", defaultAcl());
        checkHop("http://[2606:2800:220:1:248:1893:25c8:1946]/a.png", defaultAcl());
    }

    @Test
    void unsupportedProtocolsAndUnparseableUrlsAreRefused() throws IOException {
        BaseException protocol = assertThrows(BaseException.class,
                () -> checkHop("ftp://ftp.example.com/a.png", defaultAcl()));
        assertEquals(ErrorEnum.A_REMOTE_FETCH_BLOCKED.getCode(), protocol.getCode());

        assertThrows(IOException.class, () -> checkHop("file:/etc/passwd", defaultAcl()));
        assertThrows(IOException.class, () -> checkHop("example.com/a.png", defaultAcl()));
        File target = tempFile();
        try {
            assertThrows(IOException.class, () -> fetchTo(
                    "http://exa mple.com/a.png", target, ContentTypePrefix.IMAGE, defaultAcl()));
        } finally {
            target.delete();
        }
    }

    @Test
    void theGuardedEntryDeniesALiteralPrivateTargetBeforeAnythingIsWritten() throws IOException {
        File target = tempFile();
        try {
            BaseException error = assertThrows(BaseException.class, () -> fetchTo(
                    "http://127.0.0.1/a.png", target, ContentTypePrefix.IMAGE, defaultAcl()));
            assertEquals(ErrorEnum.A_REMOTE_FETCH_BLOCKED.getCode(), error.getCode());
            assertEquals(0, target.length());
        } finally {
            target.delete();
        }
    }

    @Test
    void aConfiguredDenyRuleDeniesALiteralHost() {
        EgressAcl acl = acl("{\"acl_request_scope\":\"all\",\"acl_deny_hosts\":[\"10.0.0.5\"]}");

        BaseException error = assertThrows(BaseException.class,
                () -> checkHop("http://10.0.0.5/a.png", acl));
        assertEquals(ErrorEnum.A_REMOTE_FETCH_BLOCKED.getCode(), error.getCode());
        assertTrue(error.getMessage().contains("host denied"), error.getMessage());
    }

    @Test
    void theNextHopOfARedirectIsRechecked() throws IOException {
        EgressAcl acl = defaultAcl();

        assertEquals(URI.create("http://93.184.216.34/b.png"),
                nextHop(PUBLIC_TARGET, "/b.png", 1, acl));
        assertEquals(URI.create("http://8.8.8.8/c.png"),
                nextHop(PUBLIC_TARGET, "http://8.8.8.8/c.png", 1, acl));

        BaseException denied = assertThrows(BaseException.class,
                () -> nextHop(PUBLIC_TARGET, "http://10.0.0.5/x.png", 1, acl));
        assertEquals(ErrorEnum.A_REMOTE_FETCH_BLOCKED.getCode(), denied.getCode());

        BaseException ftp = assertThrows(BaseException.class,
                () -> nextHop(PUBLIC_TARGET, "ftp://ftp.example.com/x.png", 1, acl));
        assertEquals(ErrorEnum.A_REMOTE_FETCH_BLOCKED.getCode(), ftp.getCode());
    }

    @Test
    void aChainLongerThanTheHopLimitIsRefused() throws IOException {
        int limit = EgressUrlFetcher.MAX_REDIRECTS;

        BaseException error = assertThrows(BaseException.class,
                () -> nextHop(PUBLIC_TARGET, "/f.png", limit, defaultAcl()));
        assertEquals(ErrorEnum.A_REMOTE_FETCH_BLOCKED.getCode(), error.getCode());
        assertTrue(error.getMessage().contains("over " + limit + " hops"), error.getMessage());

        assertEquals(URI.create("http://93.184.216.34/f.png"),
                nextHop(PUBLIC_TARGET, "/f.png", limit - 1, defaultAcl()));
    }

    @Test
    void aRedirectWithoutALocationHeaderIsAnIoFailure() {
        assertThrows(IOException.class, () -> nextHop(PUBLIC_TARGET, null, 1, defaultAcl()));
    }

    @Test
    void aBodyWithinTheSizeLimitIsCopiedFully() throws IOException {
        byte[] body = "hello".getBytes(StandardCharsets.UTF_8);
        ByteArrayOutputStream out = new ByteArrayOutputStream();

        copyBody(new ByteArrayInputStream(body), out);

        assertArrayEquals(body, out.toByteArray());
    }

    @Test
    void aBodyOverTheSizeLimitInterruptsTheCopy() {
        InputStream endless = new InputStream() {
            @Override
            public int read() {
                return 0;
            }

            @Override
            public int read(byte[] buffer, int offset, int length) {
                Arrays.fill(buffer, offset, offset + length, (byte) 0);
                return length;
            }
        };

        BaseException error = assertThrows(BaseException.class,
                () -> copyBody(endless, OutputStream.nullOutputStream()));
        assertEquals(ErrorEnum.A_REMOTE_FETCH_BLOCKED.getCode(), error.getCode());
        assertTrue(error.getMessage().contains("size over 100 MB"), error.getMessage());
    }

    @Test
    void theContentTypeMustMatchTheConsumerPrefixOrBeOctetStream() {
        String target = PUBLIC_TARGET;
        EgressUrlFetcher.checkContentType("image/jpeg", ContentTypePrefix.IMAGE, target);
        EgressUrlFetcher.checkContentType("Image/JPEG; charset=binary", ContentTypePrefix.IMAGE, target);
        EgressUrlFetcher.checkContentType("audio/wav", ContentTypePrefix.AUDIO, target);
        EgressUrlFetcher.checkContentType("application/octet-stream", ContentTypePrefix.IMAGE, target);

        BaseException mismatch = assertThrows(BaseException.class,
                () -> EgressUrlFetcher.checkContentType("text/html", ContentTypePrefix.IMAGE, target));
        assertEquals(ErrorEnum.A_REMOTE_FETCH_BLOCKED.getCode(), mismatch.getCode());
        String message = mismatch.getMessage();
        assertTrue(message.contains("type \"text/html\" not image/*"), message);

        assertThrows(BaseException.class,
                () -> EgressUrlFetcher.checkContentType(null, ContentTypePrefix.AUDIO, target));
    }

    @Test
    void everyReasonHasTextInBothLanguageBundlesWithMatchingPlaceholders() throws IOException {
        Properties english = bundle("i18n/messages.properties");
        Properties chinese = bundle("i18n/messages_zh_CN.properties");
        List<String> keys = List.of("A_REMOTE_FETCH_BLOCKED", "A_REMOTE_FETCH_SIZE_LIMIT",
                "A_REMOTE_FETCH_CONTENT_TYPE", "A_REMOTE_FETCH_REDIRECT_LIMIT");

        for (String key : keys) {
            assertTrue(StringUtils.isNotBlank(english.getProperty(key)), key);
            assertTrue(StringUtils.isNotBlank(chinese.getProperty(key)), key);
            assertEquals(placeholders(english.getProperty(key)),
                    placeholders(chinese.getProperty(key)), key);
        }
    }

    private static void checkHop(String url, EgressAcl acl) throws IOException {
        EgressUrlFetcher.checkHop(URI.create(url), acl);
    }

    private static void fetchTo(String url, File target, ContentTypePrefix prefix, EgressAcl acl)
            throws IOException {
        EgressUrlFetcher.fetchTo(url, target, prefix, acl);
    }

    private static URI nextHop(String current, String location, int hop, EgressAcl acl)
            throws IOException {
        return EgressUrlFetcher.nextHop(URI.create(current), location, hop, acl);
    }

    private static void copyBody(InputStream in, OutputStream out) throws IOException {
        EgressUrlFetcher.copyBody(in, out, PUBLIC_TARGET);
    }

    private static EgressAcl defaultAcl() {
        return new EgressAcl(null, List.of("http", "https"));
    }

    private static EgressAcl acl(String config) {
        ObjectNode node = (ObjectNode) JsonUtil.toJsonNode(config);
        return new EgressAcl(node, List.of("http", "https"));
    }

    private static File tempFile() throws IOException {
        return File.createTempFile("adi-fetch-test", ".png");
    }

    private static int placeholders(String text) {
        return (int) PLACEHOLDER.matcher(text).results().count();
    }

    private static Properties bundle(String resource) throws IOException {
        try (InputStream stream = EgressUrlFetcherTest.class.getClassLoader()
                .getResourceAsStream(resource);
             Reader reader = new InputStreamReader(stream, StandardCharsets.UTF_8)) {
            Properties properties = new Properties();
            properties.load(reader);
            return properties;
        }
    }

    private static void define(StaticMessageSource messages, String key, String pattern) {
        messages.addMessage(key, Locale.ROOT, pattern);
        messages.addMessage(key, Locale.getDefault(), pattern);
    }
}
