package com.moyz.adi.common.workflow;

import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.Workflow;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.helper.SseManager;
import com.moyz.adi.common.service.WorkflowComponentService;
import com.moyz.adi.common.service.WorkflowEdgeService;
import com.moyz.adi.common.service.WorkflowNodeService;
import com.moyz.adi.common.service.WorkflowRuntimeNodeService;
import com.moyz.adi.common.service.WorkflowRuntimeService;
import com.moyz.adi.common.service.WorkflowService;
import com.moyz.adi.common.util.SpringUtil;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * 运行入口的归属校验：用户不可用的工作流按不存在处理，可用的才进入启用状态检查和执行。
 * <p>
 * Ownership checks of the run entry points: a workflow the user may not use is reported as missing,
 * and only a usable one reaches the enabled check and the run.
 * </p>
 */
class WorkflowStarterAccessTest {

    private static final String WF_UUID = "wf-uuid";

    private WorkflowStarter starter;

    private WorkflowStarter self;

    private WorkflowService workflowService;

    private SseManager sseManager;

    private WorkflowNodeService nodeService;

    private User owner;

    private User stranger;

    @BeforeEach
    void setUp() {
        starter = new WorkflowStarter();
        self = mock(WorkflowStarter.class);
        workflowService = mock(WorkflowService.class);
        sseManager = mock(SseManager.class);
        nodeService = mock(WorkflowNodeService.class);
        when(sseManager.checkOrComplete(any(), anyString(), any())).thenReturn(true);
        ReflectionTestUtils.setField(starter, "self", self);
        ReflectionTestUtils.setField(starter, "workflowService", workflowService);
        ReflectionTestUtils.setField(starter, "sseManager", sseManager);
        ReflectionTestUtils.setField(starter, "workflowNodeService", nodeService);
        ReflectionTestUtils.setField(starter, "workflowEdgeService", mock(WorkflowEdgeService.class));
        ReflectionTestUtils.setField(starter, "workflowComponentService", mock(WorkflowComponentService.class));
        ReflectionTestUtils.setField(starter, "workflowRuntimeService", mock(WorkflowRuntimeService.class));
        ReflectionTestUtils.setField(starter, "workflowRuntimeNodeService", mock(WorkflowRuntimeNodeService.class));

        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any())).thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);

        owner = user(42L);
        stranger = user(7L);
    }

    @AfterEach
    void tearDown() {
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void streamingAnswersNotFoundForAWorkflowTheUserMayNotUse() {
        when(workflowService.getUsableByUuid(stranger, WF_UUID)).thenReturn(null);

        starter.streaming(stranger, WF_UUID, List.of());

        verify(sseManager).sendErrorAndComplete(eq(7L), anyString(), eq(ErrorEnum.A_WF_NOT_FOUND.getInfo()));
        verify(self, never()).asyncRun(any(), any(), any(), anyString());
    }

    @Test
    void streamingStartsTheWorkflowWhenTheUserMayUseIt() {
        Workflow workflow = workflow(true);
        when(workflowService.getUsableByUuid(owner, WF_UUID)).thenReturn(workflow);

        starter.streaming(owner, WF_UUID, List.of());

        verify(self).asyncRun(eq(owner), eq(workflow), eq(List.of()), anyString());
    }

    @Test
    void streamingChecksTheEnabledStateOnlyOfAUsableWorkflow() {
        when(workflowService.getUsableByUuid(stranger, WF_UUID)).thenReturn(workflow(false));

        starter.streaming(stranger, WF_UUID, List.of());

        verify(sseManager).sendErrorAndComplete(eq(7L), anyString(), eq(ErrorEnum.A_WF_DISABLED.getInfo()));
        verify(self, never()).asyncRun(any(), any(), any(), anyString());
    }

    @Test
    void blockingThrowsNotFoundForAWorkflowTheUserMayNotUse() {
        when(workflowService.getUsableByUuid(stranger, WF_UUID)).thenReturn(null);

        BaseException exception = assertThrows(BaseException.class, () -> starter.blocking(stranger, WF_UUID, List.of()));

        assertEquals(ErrorEnum.A_WF_NOT_FOUND.getCode(), exception.getCode());
        verifyNoInteractions(nodeService);
    }

    @Test
    void blockingChecksTheEnabledStateOnlyOfAUsableWorkflow() {
        when(workflowService.getUsableByUuid(owner, WF_UUID)).thenReturn(workflow(false));

        BaseException exception = assertThrows(BaseException.class, () -> starter.blocking(owner, WF_UUID, List.of()));

        assertEquals(ErrorEnum.A_WF_DISABLED.getCode(), exception.getCode());
        verifyNoInteractions(nodeService);
    }

    private static Workflow workflow(boolean enabled) {
        Workflow workflow = new Workflow();
        workflow.setId(11L);
        workflow.setUuid(WF_UUID);
        workflow.setIsEnable(enabled);
        return workflow;
    }

    private static User user(Long id) {
        User user = new User();
        user.setId(id);
        user.setIsAdmin(false);
        return user;
    }
}
