package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.AbstractWrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.dto.workflow.WorkflowResp;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.Workflow;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.WorkflowMapper;
import com.moyz.adi.common.util.RedisTemplateUtil;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentMatchers;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * 复制和更新后返回的归属校验：本人、已公开的、管理员可用，其余一律回答不存在。
 * <p>
 * Ownership checks of copying a workflow and of reading it back after an edit: the creator, admins
 * and — once a workflow is public — anyone may use it; everyone else is answered with not found.
 * </p>
 */
class WorkflowServiceAccessTest {

    private static final String WF_UUID = "wf-uuid";

    private static final long SOURCE_ID = 11L;

    private static final long COPY_ID = 100L;

    private WorkflowService service;

    private WorkflowMapper workflowMapper;

    private WorkflowNodeService nodeService;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), Workflow.class);
        service = new WorkflowService();
        workflowMapper = mock(WorkflowMapper.class);
        nodeService = mock(WorkflowNodeService.class);
        RedisTemplateUtil redisTemplateUtil = mock(RedisTemplateUtil.class);
        when(redisTemplateUtil.lock(anyString(), anyString(), anyLong())).thenReturn(true);
        when(nodeService.copyByWorkflowId(anyLong(), anyLong(), anyBoolean(), any()))
                .thenAnswer(invocation -> new WorkflowNodeService.CopyResult(List.of(), Map.of()));
        when(workflowMapper.insert(any(Workflow.class))).thenAnswer(invocation -> {
            invocation.<Workflow>getArgument(0).setId(COPY_ID);
            return 1;
        });
        ReflectionTestUtils.setField(service, "baseMapper", workflowMapper);
        ReflectionTestUtils.setField(service, "workflowNodeService", nodeService);
        ReflectionTestUtils.setField(service, "workflowEdgeService", mock(WorkflowEdgeService.class));
        ReflectionTestUtils.setField(service, "userService", mock(UserService.class));
        ReflectionTestUtils.setField(service, "redisTemplateUtil", redisTemplateUtil);

        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any())).thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
    }

    @AfterEach
    void tearDown() {
        ThreadContext.unload();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void ownerCopiesTheirOwnPrivateWorkflow() {
        stored(workflow(42L, false));
        ThreadContext.setCurrentUser(user(42L, false));

        WorkflowResp copy = service.copy(WF_UUID);

        assertEquals(42L, copy.getUserId());
        verify(workflowMapper).insert(any(Workflow.class));
        verify(nodeService).copyByWorkflowId(eq(SOURCE_ID), eq(COPY_ID), eq(true), any());
        assertFalse(copy.getSensitiveValuesCleared());
    }

    @Test
    void privateWorkflowIsNotFoundForAnotherUser() {
        stored(workflow(42L, false));
        ThreadContext.setCurrentUser(user(7L, false));

        BaseException exception = assertThrows(BaseException.class, () -> service.copy(WF_UUID));

        assertEquals(ErrorEnum.A_WF_NOT_FOUND.getCode(), exception.getCode());
        verify(workflowMapper, never()).insert(any(Workflow.class));
        verifyNoInteractions(nodeService);
    }

    @Test
    void publicWorkflowCanBeCopiedByAnotherUser() {
        stored(workflow(42L, true));
        ThreadContext.setCurrentUser(user(7L, false));

        WorkflowResp copy = service.copy(WF_UUID);

        assertEquals(7L, copy.getUserId());
        verify(nodeService).copyByWorkflowId(eq(SOURCE_ID), eq(COPY_ID), eq(false), any());
        assertTrue(copy.getSensitiveValuesCleared());
    }

    @Test
    void adminCopiesAnyWorkflow() {
        stored(workflow(42L, false));
        ThreadContext.setCurrentUser(user(1L, true));

        WorkflowResp copy = service.copy(WF_UUID);

        assertEquals(1L, copy.getUserId());
        verify(nodeService).copyByWorkflowId(eq(SOURCE_ID), eq(COPY_ID), eq(true), any());
        assertFalse(copy.getSensitiveValuesCleared());
    }

    @Test
    void publicListingHandsOutNoCredentials() {
        Page<Workflow> page = new Page<>(1, 10);
        page.setRecords(List.of(workflow(42L, true)));
        when(workflowMapper.selectPage(ArgumentMatchers.<Page<Workflow>>any(), any())).thenReturn(page);

        service.searchPublic("", 1, 10);

        verify(nodeService).listDtoByWfId(SOURCE_ID, false);
        verify(nodeService, never()).listDtoByWfId(anyLong());
    }

    @Test
    void editingTheBaseInfoOfAnotherUsersWorkflowIsNotFound() {
        stored(workflow(42L, false));
        ThreadContext.setCurrentUser(user(7L, false));

        BaseException exception = assertThrows(BaseException.class,
                () -> service.updateBaseInfo(WF_UUID, "title", "remark", null));

        assertEquals(ErrorEnum.A_WF_NOT_FOUND.getCode(), exception.getCode());
    }

    @Test
    void editingTheBaseInfoReturnsTheWorkflowToItsOwner() {
        stored(workflow(42L, false));
        ThreadContext.setCurrentUser(user(42L, false));

        assertEquals(42L, service.updateBaseInfo(WF_UUID, "title", "remark", null).getUserId());
    }

    @Test
    void missingFlagsCountAsFalse() {
        Workflow workflow = workflow(42L, false);
        workflow.setIsPublic(null);

        assertFalse(WorkflowService.mayUse(user(7L, false), workflow));
        assertFalse(WorkflowService.mayUse(user(7L, null), workflow));
    }

    /**
     * 模拟库里的数据：带 user_id 条件的查询只对创建者返回这条工作流，其它查询照常返回。
     * <p>
     * Stands in for the stored row: a query filtered by user_id returns the workflow only to its
     * creator, any other query returns it.
     * </p>
     */
    private void stored(Workflow workflow) {
        when(workflowMapper.selectOne(any())).thenAnswer(invocation -> {
            AbstractWrapper<?, ?, ?> query = invocation.getArgument(0);
            boolean scopedToUser = query.getSqlSegment().contains("user_id");
            return !scopedToUser || query.getParamNameValuePairs().containsValue(workflow.getUserId()) ? workflow : null;
        });
    }

    private static Workflow workflow(Long userId, boolean isPublic) {
        Workflow workflow = new Workflow();
        workflow.setId(SOURCE_ID);
        workflow.setUuid(WF_UUID);
        workflow.setTitle("workflow");
        workflow.setUserId(userId);
        workflow.setIsPublic(isPublic);
        workflow.setIsEnable(true);
        return workflow;
    }

    private static User user(Long id, Boolean isAdmin) {
        User user = new User();
        user.setId(id);
        user.setIsAdmin(isAdmin);
        return user;
    }
}
