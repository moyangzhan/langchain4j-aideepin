package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.entity.KnowledgeBaseMessage;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.KnowledgeBaseMessageMapper;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Pins the ownership rule of {@code KnowledgeBaseChatService.softDelete}: a non-admin can
 * delete only their own chat records, an admin any record.
 */
class KnowledgeBaseChatServiceSoftDeleteAuthorizationTest {

    private KnowledgeBaseChatService knowledgeBaseChatService;
    private KnowledgeBaseMessageMapper knowledgeBaseMessageMapper;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), KnowledgeBaseMessage.class);
        knowledgeBaseChatService = new KnowledgeBaseChatService();
        knowledgeBaseMessageMapper = mock(KnowledgeBaseMessageMapper.class);
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any())).thenAnswer(invocation -> invocation.getArgument(0));
        when(messageSource.getMessage(any(String.class), any(), any(), any())).thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
        ReflectionTestUtils.setField(knowledgeBaseChatService, "baseMapper", knowledgeBaseMessageMapper);
    }

    @AfterEach
    void tearDown() {
        ThreadContext.unload();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void nonAdminCannotDeleteAnotherUsersRecord() {
        ThreadContext.setCurrentUser(user(3L, false));
        when(knowledgeBaseMessageMapper.selectOne(any())).thenReturn(null);

        BaseException exception = assertThrows(BaseException.class,
                () -> knowledgeBaseChatService.softDelete("alice-record"));

        assertEquals(ErrorEnum.A_DATA_NOT_FOUND.getCode(), exception.getCode());
        verify(knowledgeBaseMessageMapper, never()).update(any(), any());
    }

    @Test
    void nonAdminDeletesOwnRecord() {
        KnowledgeBaseMessage own = new KnowledgeBaseMessage();
        own.setId(9L);
        own.setUserId(4L);
        ThreadContext.setCurrentUser(user(4L, false));
        when(knowledgeBaseMessageMapper.selectOne(any())).thenReturn(own);
        when(knowledgeBaseMessageMapper.update(any(), any())).thenReturn(1);

        assertTrue(knowledgeBaseChatService.softDelete("own-record"));
    }

    @Test
    void adminDeletesAnyRecordWithoutOwnershipLookup() {
        ThreadContext.setCurrentUser(user(1L, true));
        when(knowledgeBaseMessageMapper.update(any(), any())).thenReturn(1);

        assertTrue(knowledgeBaseChatService.softDelete("anyone-record"));
        verify(knowledgeBaseMessageMapper, never()).selectOne(any());
    }

    private static User user(Long id, boolean isAdmin) {
        User user = new User();
        user.setId(id);
        user.setIsAdmin(isAdmin);
        return user;
    }
}
