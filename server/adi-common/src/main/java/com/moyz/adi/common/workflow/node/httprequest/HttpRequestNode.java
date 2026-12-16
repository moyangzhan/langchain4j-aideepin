package com.moyz.adi.common.workflow.node.httprequest;

import com.aliyun.core.utils.StringUtils;
import com.moyz.adi.common.dto.workflow.WfNodeWarning;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.workflow.NodeProcessResult;
import com.moyz.adi.common.workflow.WfNodeState;
import com.moyz.adi.common.workflow.WfState;
import com.moyz.adi.common.workflow.data.NodeIOData;
import com.moyz.adi.common.workflow.node.AbstractWfNode;
import com.moyz.adi.common.workflow.metrics.HttpRequestMetrics;
import lombok.extern.slf4j.Slf4j;
import org.apache.http.Consts;
import org.apache.http.client.config.RequestConfig;
import org.apache.http.client.methods.CloseableHttpResponse;
import org.apache.http.client.methods.HttpGet;
import org.apache.http.client.methods.HttpPost;
import org.apache.http.client.methods.HttpUriRequest;
import org.apache.http.entity.ContentType;
import org.apache.http.entity.StringEntity;
import org.apache.http.entity.mime.MultipartEntityBuilder;
import org.apache.http.entity.mime.content.FileBody;
import org.apache.http.impl.client.CloseableHttpClient;
import org.apache.http.impl.client.DefaultHttpRequestRetryHandler;
import org.apache.http.impl.client.HttpClients;
import org.apache.http.util.EntityUtils;
import org.jsoup.Jsoup;
import org.jsoup.nodes.Document;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.File;
import java.io.IOException;
import java.net.URI;
import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import java.util.Locale;
import java.util.Set;

import static com.moyz.adi.common.cosntant.AdiConstant.FORM_DATA_BOUNDARY_PRE;
import static com.moyz.adi.common.cosntant.AdiConstant.WorkflowConstant.DEFAULT_ERROR_OUTPUT_PARAM_NAME;
import static com.moyz.adi.common.cosntant.AdiConstant.WorkflowConstant.DEFAULT_OUTPUT_PARAM_NAME;
import static org.springframework.http.HttpHeaders.CONTENT_TYPE;

@Slf4j
public class HttpRequestNode extends AbstractWfNode {

    public HttpRequestNode(WorkflowComponent wfComponent, WorkflowNode node, WfState wfState, WfNodeState nodeState) {
        super(wfComponent, node, wfState, nodeState);
        state.setMetrics(new HttpRequestMetrics());
    }

    /**
     * Header names whose values carry no credentials and may survive a copy or a stripped listing;
     * matched case-insensitively against the configured header name.
     */
    private static final Set<String> NON_SENSITIVE_HEADERS = Set.of(
            "accept", "accept-encoding", "accept-language", "cache-control", "connection",
            "content-type", "referer", "user-agent");

    /**
     * Clears every header value not whitelisted in {@link #NON_SENSITIVE_HEADERS}; names are kept.
     *
     * @return true when at least one non-empty value was cleared
     */
    public static boolean clearSensitiveValues(ObjectNode nodeConfig) {
        if (!(nodeConfig.get("headers") instanceof ArrayNode headers)) {
            return false;
        }
        boolean cleared = false;
        for (JsonNode header : headers) {
            if (!(header instanceof ObjectNode headerObject)
                    || !headerObject.hasNonNull("value")
                    || headerObject.get("value").asText().isEmpty()
                    || NON_SENSITIVE_HEADERS.contains(headerName(headerObject))) {
                continue;
            }
            headerObject.put("value", "");
            cleared = true;
        }
        return cleared;
    }

    private static String headerName(ObjectNode headerObject) {
        JsonNode name = headerObject.get("name");
        return null == name ? "" : name.asText().trim().toLowerCase(Locale.ROOT);
    }

    /**
     * 保存工作流时的静态检查：按节点配置里的 URL 判定协议、端口、拒绝主机，主机是 IP 字面量时还判定请求范围。
     * 域名要到运行时解析后才判定。不阻止保存；URL 为空或无法解析时不做判定。
     * <p>
     * Static check run when a workflow is saved: judges the protocol, port and deny hosts from the
     * URL in the node config, plus the request scope when the host is an IP literal. Host names are
     * only judged at run time, after resolution. Never blocks the save, and a URL that is empty or
     * cannot be parsed is not judged at all.
     * </p>
     *
     * @return 会被拒绝时返回目标与原因，否则 null / the target and its reason when it will be refused, otherwise null
     */
    public static WfNodeWarning checkOnSave(ObjectNode nodeConfig, ObjectNode componentConfig) {
        HttpRequestNodeConfig config = JsonUtil.fromJson(nodeConfig, HttpRequestNodeConfig.class);
        if (null == config) {
            return null;
        }
        HttpRequestGuard.RefusedTarget refused = HttpRequestGuard.checkOnSave(
                HttpRequestAcl.fromConfig(componentConfig), config.getUrl());
        if (null == refused) {
            return null;
        }
        WfNodeWarning warning = new WfNodeWarning();
        warning.setTarget(refused.target());
        warning.setReason(refused.reason());
        return warning;
    }

    protected NodeProcessResult onProcess() {
        List<NodeIOData> outputData = new ArrayList<>();

        HttpRequestNodeConfig nodeConfig = checkAndGetConfig(HttpRequestNodeConfig.class);
        int timeoutMs = nodeConfig.getTimeout() * 1000;
        RequestConfig requestConfig = RequestConfig.custom()
                .setConnectionRequestTimeout(timeoutMs)
                .setConnectTimeout(timeoutMs)
                .setSocketTimeout(timeoutMs)
                .build();
        String url = appendParams(nodeConfig.getUrl(), nodeConfig.getParams());
        HttpRequestGuard guard = new HttpRequestGuard(HttpRequestAcl.fromConfig(wfComponent.getComponentConfig()));
        HttpRequestAcl.Denial denial = guard.checkTarget(URI.create(url));
        if (null != denial) {
            throw guard.blocked(denial);
        }
        try (CloseableHttpClient httpClient = HttpClients.custom()
                .setDefaultRequestConfig(requestConfig)
                .setRetryHandler(new DefaultHttpRequestRetryHandler(nodeConfig.getRetryTimes(), true))
                .setDnsResolver(guard.dnsResolver())
                .setRedirectStrategy(guard.redirectStrategy())
                .build()) {
            String contentType = nodeConfig.getContentType();
            HttpUriRequest httpRequest;
            if (HttpGet.METHOD_NAME.equalsIgnoreCase(nodeConfig.getMethod())) {
                httpRequest = new HttpGet(url);
                httpRequest.setHeader(CONTENT_TYPE, contentType);
                setHeaders(httpRequest, nodeConfig.getHeaders());
            } else if (HttpPost.METHOD_NAME.equalsIgnoreCase(nodeConfig.getMethod())) {
                HttpPost httpPost = new HttpPost(url);
                httpRequest = httpPost;
                httpRequest.setHeader(CONTENT_TYPE, contentType);
                setHeaders(httpRequest, nodeConfig.getHeaders());
                if (contentType.equalsIgnoreCase("text/plain")) {
                    StringEntity jsonEntity = new StringEntity(nodeConfig.getTextBody(), ContentType.TEXT_PLAIN.withCharset(Consts.UTF_8));
                    httpPost.setEntity(jsonEntity);
                } else if (contentType.equalsIgnoreCase("application/json")) {
                    StringEntity jsonEntity = new StringEntity(JsonUtil.toJson(nodeConfig.getJsonBody()), ContentType.APPLICATION_JSON.withCharset(Consts.UTF_8));
                    httpPost.setEntity(jsonEntity);
                } else if (contentType.equalsIgnoreCase("multipart/form-data")) {
                    MultipartEntityBuilder entityBuilder = MultipartEntityBuilder.create();
                    if (nodeConfig.getFormDataBody() != null) {
                        for (HttpRequestNodeConfig.Param entry : nodeConfig.getFormDataBody()) {
                            if (entry.getValue() instanceof File) {
                                entityBuilder.addPart(entry.getName(), new FileBody((File) entry.getValue()));
                            } else {
                                entityBuilder.addTextBody(entry.getName(), entry.getValue().toString());
                            }
                        }
                    }
                    String boundary = FORM_DATA_BOUNDARY_PRE + System.currentTimeMillis();
                    entityBuilder.setBoundary(boundary);
                    httpPost.setEntity(entityBuilder.build());
                    httpRequest.setHeader(CONTENT_TYPE, "multipart/form-data; boundary=" + boundary);
                } else if (contentType.equalsIgnoreCase("application/x-www-from-urlencoded")) {
                    StringEntity jsonEntity = new StringEntity(JsonUtil.toJson(nodeConfig.getFormUrlencodedBody()), ContentType.APPLICATION_FORM_URLENCODED.withCharset(Consts.UTF_8));
                    httpPost.setEntity(jsonEntity);
                }
            } else {
                log.error("Unsupported request method:{}", nodeConfig.getMethod());
                throw new RuntimeException();
            }
            try (CloseableHttpResponse response = httpClient.execute(httpRequest)) {
                int statusCode = response.getStatusLine().getStatusCode();
                String responseBody = EntityUtils.toString(response.getEntity(), Consts.UTF_8);
                //记录 HTTP 指标 | Record HTTP metrics
                HttpRequestMetrics httpMetrics = (HttpRequestMetrics) state.getMetrics();
                httpMetrics.setHttpStatusCode(statusCode);
                httpMetrics.setHttpMethod(nodeConfig.getMethod());
                if (Boolean.TRUE.equals(nodeConfig.getClearHtml())) {
                    Document doc = Jsoup.parse(responseBody);
                    responseBody = doc.body().text();
                }
                if (statusCode == 200) {
                    NodeIOData output = NodeIOData.createByText(DEFAULT_OUTPUT_PARAM_NAME, "响应内容", responseBody);
                    outputData.add(output);
                } else {
                    log.error("Request failed:{}", response);
                    NodeIOData output = NodeIOData.createByText(DEFAULT_OUTPUT_PARAM_NAME, "错误内容", responseBody);
                    outputData.add(output);
                }
                outputData.add(NodeIOData.createByText("status_code", "http状态码", String.valueOf(statusCode)));
            }
        } catch (HttpRequestGuard.BlockedRedirectException e) {
            throw guard.blocked(e.denial());
        } catch (HttpRequestGuard.BlockedAddressException e) {
            throw guard.blocked(e.denial());
        } catch (IOException e) {
            log.error("Request failed:{}", e.getMessage());
            //IO 异常时仍记录请求方法 | Record HTTP method even on IO failure
            ((HttpRequestMetrics) state.getMetrics()).setHttpMethod(nodeConfig.getMethod());
        }
        return NodeProcessResult.builder().content(outputData).build();
    }

    private String appendParams(String url, List<HttpRequestNodeConfig.Param> params) {
        String result = "";
        if (!params.isEmpty()) {
            //获取Map集合中的键集合
            Iterator<HttpRequestNodeConfig.Param> iterator = params.iterator();
            StringBuilder stringBuffer = new StringBuilder();
            while (iterator.hasNext()) {
                HttpRequestNodeConfig.Param item = iterator.next();
                String value = item.getValue().toString();
                stringBuffer.append("&");
                stringBuffer.append(item.getName());
                stringBuffer.append("=");
                stringBuffer.append(value);
            }
            result = stringBuffer.toString();
        }
        if (StringUtils.isBlank(result)) {
            return url;
        } else {
            if (url.contains("?")) {
                return url + result;
            } else {
                return url + "?" + result;
            }
        }
    }

    private void setHeaders(HttpUriRequest httpRequest, List<HttpRequestNodeConfig.Param> headers) {
        for (HttpRequestNodeConfig.Param entry : headers) {
            httpRequest.addHeader(entry.getName(), entry.getValue().toString());
        }
    }
}
