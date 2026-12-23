package com.moyz.adi.common.workflow;

import com.moyz.adi.common.dto.workflow.WfRuntimeNodeDto;
import com.moyz.adi.common.dto.workflow.WfRuntimeResp;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.Workflow;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.helper.SseManager;
import com.moyz.adi.common.service.WorkflowRuntimeNodeService;
import com.moyz.adi.common.service.WorkflowRuntimeService;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import com.moyz.adi.common.workflow.node.httprequest.HttpRequestNode;
import org.bsc.langgraph4j.langchain4j.generators.StreamingChatGenerator;
import org.bsc.langgraph4j.state.AgentState;
import org.bsc.langgraph4j.streaming.StreamingOutput;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.MessageSource;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.context.support.StaticMessageSource;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.validation.beanvalidation.LocalValidatorFactoryBean;
import org.springframework.web.servlet.mvc.method.annotation.ResponseBodyEmitter.DataWithMediaType;
import org.springframework.web.servlet.mvc.method.annotation.SseEmitter;
import tools.jackson.databind.node.ObjectNode;

import java.io.IOException;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.CompletionException;

import static com.moyz.adi.common.cosntant.AdiConstant.WorkflowConstant.NODE_PROCESS_STATUS_FAIL;
import static com.moyz.adi.common.cosntant.AdiConstant.WorkflowConstant.WORKFLOW_PROCESS_STATUS_FAIL;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 工作流引擎对节点错误的上报：节点主动抛出的业务错误沿异常链原样透出并保留自身文案，其余错误沿用异常本身的文案；
 * 出错的节点先于结束事件被推送，流式节点的失败同样被标记。
 * <p>
 * How the workflow engine reports node errors: a business exception raised by a node surfaces
 * unchanged through the cause chain and keeps its own text, while any other error keeps the text
 * of the exception. The failed node is pushed before the terminal event, and a streaming node's
 * failure is marked as well.
 * </p>
 */
class WorkflowEngineErrorTest {

    private static final String SSE_UUID = "sse-error-test";

    private GenericApplicationContext context;
    private SseManager sseManager;
    private WorkflowRuntimeService runtimeService;
    private WorkflowRuntimeNodeService runtimeNodeService;

    @BeforeEach
    void setup() {
        StaticMessageSource messages = new StaticMessageSource();
        messages.setUseCodeAsDefaultMessage(true);
        define(messages, "A_WF_HTTP_TARGET_BLOCKED", "target {0} rejected: {1}");
        define(messages, "A_WF_HTTP_DENIAL_NON_PUBLIC_ADDRESS", "non-public {0}");
        define(messages, "B_WF_NODE_ERROR", "node [{0}]: {1}");
        define(messages, "B_WF_PARALLEL_CONDITIONAL_BRANCH", "parallel nodes cannot contain conditional branches");
        context = new GenericApplicationContext();
        context.registerBean("messageSource", MessageSource.class, () -> messages);
        context.registerBean("beanValidator", LocalValidatorFactoryBean.class, LocalValidatorFactoryBean::new);
        context.registerBean(SseManager.class);
        context.refresh();
        sseManager = context.getBean(SseManager.class);
        new SpringUtil().setApplicationContext(context);
    }

    @AfterEach
    void cleanup() {
        context.close();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void businessExceptionIsPickedFromTheCauseChain() {
        BaseException business = new BaseException(ErrorEnum.A_WF_HTTP_TARGET_BLOCKED.getCode(), "blocked");

        assertSame(business, WorkflowEngine.baseExceptionIn(business));
        assertSame(business, WorkflowEngine.baseExceptionIn(new RuntimeException(new IllegalStateException(business))));
        assertNull(WorkflowEngine.baseExceptionIn(new RuntimeException(new IllegalStateException("plain"))));
        assertNull(WorkflowEngine.baseExceptionIn(null));
    }

    @Test
    void aCauseChainThatLoopsIntoItselfDoesNotHang() {
        RuntimeException first = new RuntimeException();
        RuntimeException second = new RuntimeException(first);
        first.initCause(second);

        assertNull(WorkflowEngine.baseExceptionIn(second));
        assertNull(WorkflowEngine.rawMessage(second));
    }

    @Test
    void errorMessagePrefersTheBusinessTextOverTheWrappers() {
        BaseException business = new BaseException(ErrorEnum.A_WF_HTTP_TARGET_BLOCKED.getCode(), "blocked");

        assertEquals("blocked",
                WorkflowEngine.errorMessage(new RuntimeException("process error", business)));
        assertEquals("plain failure", WorkflowEngine.errorMessage(new RuntimeException("plain failure")));
    }

    @Test
    void errorMessageReplacesTheInternalParallelBranchError() {
        RuntimeException internal = new RuntimeException(
                "parallel node doesn't support conditional branch, but on [n1] a conditional branch on edge have been found!");

        assertEquals("parallel nodes cannot contain conditional branches", WorkflowEngine.errorMessage(internal));
    }

    @Test
    void recordStreamingFailureKeepsTheEarliestFailure() {
        WfState wfState = new WfState(new User(), List.of(), "run");
        WorkflowNode first = workflowNode("http://127.0.0.1:1/first");
        WorkflowNode second = workflowNode("http://127.0.0.1:1/second");
        Throwable firstError = new IllegalStateException("first");

        wfState.recordStreamingFailure(first, firstError);
        wfState.recordStreamingFailure(second, new IllegalStateException("second"));

        assertSame(first, wfState.getFailedStreamingNode().node());
        assertSame(firstError, wfState.getFailedStreamingNode().error());
    }

    @Test
    void reasonOfABlockedNodeSurvivesTheWrapperAddedByTheNodeFramework() {
        HttpRequestNode node = new HttpRequestNode(component(), workflowNode("http://127.0.0.1:1/ok"),
                new WfState(new User(), List.of(), "run"), new WfNodeState());

        RuntimeException wrapper = assertThrows(RuntimeException.class, () -> node.process(null, null));

        assertEquals(ErrorEnum.A_WF_HTTP_TARGET_BLOCKED.getCode(),
                WorkflowEngine.baseExceptionIn(wrapper).getCode());
        assertEquals("target http://127.0.0.1:1 rejected: non-public 127.0.0.1",
                WorkflowEngine.errorMessage(wrapper));
        assertEquals("process error:" + ErrorEnum.A_WF_HTTP_TARGET_BLOCKED.getCode()
                        + ": target http://127.0.0.1:1 rejected: non-public 127.0.0.1",
                node.getState().getProcessStatusRemark());
    }

    @Test
    void reportedErrorNamesTheNode() {
        HttpRequestNode node = new HttpRequestNode(component(), workflowNode("http://127.0.0.1:1/ok"),
                new WfState(new User(), List.of(), "run"), new WfNodeState());
        RuntimeException wrapper = assertThrows(RuntimeException.class, () -> node.process(null, null));
        BaseException reported = WorkflowEngine.withNodeTitle("调用内网接口", WorkflowEngine.baseExceptionIn(wrapper));

        assertEquals(ErrorEnum.A_WF_HTTP_TARGET_BLOCKED.getCode(), reported.getCode());
        assertEquals("node [调用内网接口]: target http://127.0.0.1:1 rejected: non-public 127.0.0.1",
                WorkflowEngine.errorMessage(reported));
        assertEquals("A0100: node [回答]: model not found",
                WorkflowEngine.withNodeTitle("回答", new BaseException("A0100", "model not found")).getMessage());
    }

    @Test
    void nodeFailureLocatesTheNodeAndCarriesItsOwnReason() {
        WorkflowNode node = workflowNode("http://127.0.0.1:1/ok");
        node.setTitle("调用内网接口");
        RuntimeException wrapper = assertThrows(RuntimeException.class, () -> new HttpRequestNode(component(), node,
                new WfState(new User(), List.of(), "run"), new WfNodeState()).process(null, null));

        WorkflowEngine.NodeFailure failure = WorkflowEngine.nodeFailure(node, wrapper);

        assertEquals("[NODE_ERROR_http-node]", failure.event());
        assertEquals("target http://127.0.0.1:1 rejected: non-public 127.0.0.1", failure.reason());
        assertEquals("node [调用内网接口]: target http://127.0.0.1:1 rejected: non-public 127.0.0.1",
                WorkflowEngine.errorMessage(failure.reported()));
    }

    @Test
    void nodeFailureWithoutABusinessReasonUsesTheGenericRunError() {
        WorkflowNode node = workflowNode("http://example.com/ok");

        WorkflowEngine.NodeFailure failure = WorkflowEngine.nodeFailure(node, new NullPointerException());

        assertEquals("[NODE_ERROR_http-node]", failure.event());
        assertEquals(ErrorEnum.B_WF_RUN_ERROR.getCode(), failure.reported().getCode());
        assertEquals(failure.reported().getInfo(), failure.reason());
    }

    @Test
    void streamingFailureKeepsTheModelsOwnText() {
        WorkflowNode node = workflowNode("http://example.com/ok");
        node.setTitle("回答");

        WorkflowEngine.NodeFailure failure = WorkflowEngine.streamingNodeFailure(node,
                new RuntimeException(new IllegalStateException("Incorrect API key provided")));

        assertEquals("[NODE_ERROR_http-node]", failure.event());
        assertEquals("Incorrect API key provided", failure.reason());
        assertEquals(ErrorEnum.B_WF_RUN_ERROR.getCode(), failure.reported().getCode());
        assertEquals("node [回答]: Incorrect API key provided", failure.reported().getInfo());
    }

    @Test
    void streamingFailureKeepsATextThatAddsSomethingToItsCause() {
        assertEquals("Retried 3 times", WorkflowEngine.rawMessage(
                new IllegalStateException("Retried 3 times", new IOException("timeout"))));
    }

    @Test
    void streamingFailureWithoutAnyTextFallsBackToTheGenericRunError() {
        WorkflowNode node = workflowNode("http://example.com/ok");

        WorkflowEngine.NodeFailure failure = WorkflowEngine.streamingNodeFailure(node, new RuntimeException());

        assertEquals("[NODE_ERROR_http-node]", failure.event());
        assertEquals(ErrorEnum.B_WF_RUN_ERROR.getCode(), failure.reported().getCode());
        assertEquals(failure.reported().getInfo(), failure.reason());
    }

    @Test
    void streamingFailureOfABusinessErrorIsReportedLikeAnyNodeFailure() {
        WorkflowNode node = workflowNode("http://example.com/ok");
        node.setTitle("回答");

        WorkflowEngine.NodeFailure failure = WorkflowEngine.streamingNodeFailure(node,
                new BaseException(ErrorEnum.A_WF_HTTP_TARGET_BLOCKED.getCode(), "blocked"));

        assertEquals("blocked", failure.reason());
        assertEquals("node [回答]: blocked", failure.reported().getInfo());
    }

    @Test
    void streamingCallbackRecordsTheFailedNodeAndStillHandsTheErrorToTheGenerator() {
        WfState wfState = new WfState(new User(), List.of(), "run");
        WorkflowNode node = workflowNode("http://example.com/ok");
        StreamingChatGenerator<AgentState> generator = StreamingChatGenerator.builder()
                .mapResult(response -> Map.of("completeResult", response.aiMessage().text()))
                .startingNode(node.getUuid())
                .startingState(new WfNodeState())
                .build();
        WorkflowUtil.NodeFailureAwareHandler handler
                = new WorkflowUtil.NodeFailureAwareHandler(wfState, node, generator.handler());
        IllegalStateException modelError = new IllegalStateException("Incorrect API key provided");

        assertNull(wfState.getFailedStreamingNode());
        handler.onPartialResponse("he");
        handler.onError(modelError);
        handler.onError(new IllegalStateException("reported again"));

        assertSame(node, wfState.getFailedStreamingNode().node());
        assertSame(modelError, wfState.getFailedStreamingNode().error());
        List<String> chunks = new ArrayList<>();
        CompletionException thrown = assertThrows(CompletionException.class, () -> {
            for (StreamingOutput<AgentState> output : generator) {
                chunks.add(output.chunk());
            }
        });
        assertEquals(List.of("he"), chunks);
        assertSame(modelError, thrown.getCause());
    }

    @Test
    void runNodePushesTheNodeErrorBeforeThrowingIt() {
        RecordingEmitter emitter = registerStream(null);
        WorkflowNode node = workflowNode("http://127.0.0.1:1/ok");
        node.setTitle("调用内网接口");
        WorkflowEngine engine = engine(new WfState(new User(), List.of(), "run"));

        BaseException reported = assertThrows(BaseException.class,
                () -> ReflectionTestUtils.invokeMethod(engine, "runNode", node, new WfNodeState()));

        List<String> events = emitter.eventNames();
        assertEquals("[NODE_RUN_http-node]", events.get(0));
        assertEquals("[NODE_ERROR_http-node]", events.get(events.size() - 1));
        assertTrue(emitter.frames().get(events.size() - 1)
                .contains("data: target http://127.0.0.1:1 rejected: non-public 127.0.0.1"));
        assertEquals(ErrorEnum.A_WF_HTTP_TARGET_BLOCKED.getCode(), reported.getCode());
        assertEquals(ErrorEnum.A_WF_HTTP_TARGET_BLOCKED.getCode()
                        + ": node [调用内网接口]: target http://127.0.0.1:1 rejected: non-public 127.0.0.1",
                reported.getMessage());
    }

    @Test
    void aFailedNodeErrorPushDoesNotReplaceTheNodeError() {
        registerStream("[NODE_ERROR_");
        WorkflowNode node = workflowNode("http://127.0.0.1:1/ok");
        WorkflowEngine engine = engine(new WfState(new User(), List.of(), "run"));

        BaseException reported = assertThrows(BaseException.class,
                () -> ReflectionTestUtils.invokeMethod(engine, "runNode", node, new WfNodeState()));

        assertEquals(ErrorEnum.A_WF_HTTP_TARGET_BLOCKED.getCode(), reported.getCode());
        assertNull(sseManager.get(SSE_UUID));
    }

    @Test
    void streamingFailureIsReportedAsANodeFailure() {
        RecordingEmitter emitter = registerStream(null);
        WorkflowNode node = workflowNode("http://example.com/ok");
        node.setTitle("回答");
        WfNodeState nodeState = new WfNodeState();
        WfState wfState = new WfState(new User(), List.of(), "run");
        wfState.getCompletedNodes().add(new HttpRequestNode(component(), node, wfState, nodeState));
        WfRuntimeNodeDto runtimeNode = runtimeNode();
        runtimeNode.setNodeId(node.getId());
        wfState.getRuntimeNodes().add(runtimeNode);
        wfState.recordStreamingFailure(node, new IllegalStateException("Incorrect API key provided"));
        WorkflowEngine engine = engine(wfState);

        ReflectionTestUtils.invokeMethod(engine, "errorWhenExe",
                new CompletionException(new IllegalStateException("Incorrect API key provided")));

        assertEquals(List.of("[NODE_ERROR_http-node]", "[ERROR]"), emitter.eventNames());
        assertTrue(emitter.frames().get(0).contains("data: Incorrect API key provided"));
        verify(runtimeService).updateStatusWithCheckpoint(eq(2001L), eq(WORKFLOW_PROCESS_STATUS_FAIL),
                eq("node [回答]: Incorrect API key provided"), anyLong(), any());
        verify(runtimeNodeService).updateOutput(3001L, nodeState);
        assertEquals(NODE_PROCESS_STATUS_FAIL, nodeState.getProcessStatus());
        assertEquals("process error:Incorrect API key provided", nodeState.getProcessStatusRemark());
    }

    @Test
    void withoutAStreamingFailureTheRunKeepsItsOwnErrorText() {
        RecordingEmitter emitter = registerStream(null);
        WorkflowEngine engine = engine(new WfState(new User(), List.of(), "run"));

        ReflectionTestUtils.invokeMethod(engine, "errorWhenExe", new IllegalStateException("plain failure"));

        assertEquals(List.of("[ERROR]"), emitter.eventNames());
        verify(runtimeService).updateStatusWithCheckpoint(eq(2001L), eq(WORKFLOW_PROCESS_STATUS_FAIL),
                eq("plain failure"), anyLong(), any());
        verify(runtimeNodeService, never()).updateOutput(anyLong(), any());
    }

    private RecordingEmitter registerStream(String failingEvent) {
        RecordingEmitter emitter = new RecordingEmitter(failingEvent);
        sseManager.register(SSE_UUID, emitter);
        return emitter;
    }

    private WorkflowEngine engine(WfState wfState) {
        runtimeService = mock(WorkflowRuntimeService.class);
        runtimeNodeService = mock(WorkflowRuntimeNodeService.class);
        when(runtimeNodeService.createByState(any(), anyLong(), anyLong(), any())).thenReturn(runtimeNode());
        WorkflowEngine engine = new WorkflowEngine(new Workflow(), sseManager, List.of(component()), List.of(), List.of(),
                runtimeService, runtimeNodeService);
        User user = new User();
        user.setId(1L);
        WfRuntimeResp runtime = new WfRuntimeResp();
        runtime.setId(2001L);
        ReflectionTestUtils.setField(engine, "sseUuid", SSE_UUID);
        ReflectionTestUtils.setField(engine, "user", user);
        ReflectionTestUtils.setField(engine, "wfRuntimeResp", runtime);
        ReflectionTestUtils.setField(engine, "wfState", wfState);
        return engine;
    }

    private static WfRuntimeNodeDto runtimeNode() {
        WfRuntimeNodeDto runtimeNode = new WfRuntimeNodeDto();
        runtimeNode.setId(3001L);
        runtimeNode.setUuid("rt-node");
        return runtimeNode;
    }

    private static WorkflowComponent component() {
        WorkflowComponent component = new WorkflowComponent();
        component.setId(15L);
        component.setName(WfComponentNameEnum.HTTP_REQUEST.getName());
        return component;
    }

    private static WorkflowNode workflowNode(String url) {
        WorkflowNode node = new WorkflowNode();
        node.setId(100L);
        node.setUuid("http-node");
        node.setTitle("HTTP");
        node.setWorkflowComponentId(15L);
        node.setNodeConfig((ObjectNode) JsonUtil.toJsonNode("{\"method\":\"GET\",\"url\":\"" + url + "\",\"headers\":[],"
                + "\"params\":[],\"content_type\":\"application/json\",\"timeout\":3,\"retry_times\":0}"));
        return node;
    }

    private static void define(StaticMessageSource messages, String key, String pattern) {
        messages.addMessage(key, Locale.ROOT, pattern);
        messages.addMessage(key, Locale.getDefault(), pattern);
    }

    /**
     * SSE 发送端的替身：把每个事件帧按文本记下来，并可以让指定事件在推送时像断线一样失败
     * <p>
     * Stand-in for the SSE emitter: records every event frame as text, and can make one named event
     * fail on send like a dropped connection.
     * </p>
     */
    private static final class RecordingEmitter extends SseEmitter {
        private final List<String> frames = new ArrayList<>();
        private final String failingEvent;

        RecordingEmitter(String failingEvent) {
            this.failingEvent = failingEvent;
        }

        @Override
        public void send(SseEventBuilder builder) throws IOException {
            StringBuilder frame = new StringBuilder();
            for (DataWithMediaType item : builder.build()) {
                frame.append(item.getData());
            }
            if (frame.toString().startsWith("event:" + failingEvent)) {
                throw new IOException("connection reset");
            }
            frames.add(frame.toString());
        }

        List<String> frames() {
            return frames;
        }

        List<String> eventNames() {
            return frames.stream().map(frame -> frame.substring("event:".length(), frame.indexOf('\n'))).toList();
        }
    }
}
