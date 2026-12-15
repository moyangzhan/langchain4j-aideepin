package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.entity.KnowledgeBase;
import com.moyz.adi.common.entity.KnowledgeBaseMessage;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.KnowledgeBaseMapper;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

class KnowledgeBaseServiceAuthorizationTest {

    private KnowledgeBaseService knowledgeBaseService;
    private KnowledgeBaseMapper knowledgeBaseMapper;
    private KnowledgeBaseChatService knowledgeBaseChatService;
    private StringRedisTemplate stringRedisTemplate;
    private KbDocumentService kbDocumentService;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), KnowledgeBase.class);
        knowledgeBaseService = new KnowledgeBaseService();
        knowledgeBaseMapper = mock(KnowledgeBaseMapper.class);
        knowledgeBaseChatService = mock(KnowledgeBaseChatService.class);
        stringRedisTemplate = mock(StringRedisTemplate.class);
        kbDocumentService = mock(KbDocumentService.class);
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any())).thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
        ReflectionTestUtils.setField(knowledgeBaseService, "baseMapper", knowledgeBaseMapper);
        ReflectionTestUtils.setField(knowledgeBaseService, "knowledgeBaseChatService", knowledgeBaseChatService);
        ReflectionTestUtils.setField(knowledgeBaseService, "stringRedisTemplate", stringRedisTemplate);
        ReflectionTestUtils.setField(knowledgeBaseService, "kbDocumentService", kbDocumentService);
    }

    @AfterEach
    void tearDown() {
        ThreadContext.unload();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void privateKnowledgeBaseRejectsNonOwner() {
        KnowledgeBase knowledgeBase = knowledgeBase(11L, 42L, false);
        when(knowledgeBaseMapper.selectOne(any())).thenReturn(knowledgeBase);
        ThreadContext.setCurrentUser(user(7L, false));

        BaseException exception = assertThrows(BaseException.class,
                () -> knowledgeBaseService.getReadableOrThrow("private-kb"));

        assertEquals(ErrorEnum.A_DATA_NOT_FOUND.getCode(), exception.getCode());
    }

    @Test
    void privateKnowledgeBaseAllowsOwnerAndAdmin() {
        KnowledgeBase knowledgeBase = knowledgeBase(11L, 42L, false);
        when(knowledgeBaseMapper.selectOne(any())).thenReturn(knowledgeBase);

        ThreadContext.setCurrentUser(user(42L, false));
        assertSame(knowledgeBase, knowledgeBaseService.getReadableOrThrow("private-kb"));

        ThreadContext.setCurrentUser(user(7L, true));
        assertSame(knowledgeBase, knowledgeBaseService.getReadableOrThrow("private-kb"));
    }

    @Test
    void publicKnowledgeBaseAllowsAnyAuthenticatedUser() {
        KnowledgeBase knowledgeBase = knowledgeBase(11L, 42L, true);
        when(knowledgeBaseMapper.selectOne(any())).thenReturn(knowledgeBase);
        ThreadContext.setCurrentUser(user(7L, false));

        assertDoesNotThrow(() -> knowledgeBaseService.getReadableOrThrow("public-kb"));
    }

    @Test
    void qaReadChecksTheOwningKnowledgeBase() {
        KnowledgeBaseMessage chatRecord = new KnowledgeBaseMessage();
        chatRecord.setKbUuid("private-kb");
        when(knowledgeBaseChatService.getOrThrow("qa-record")).thenReturn(chatRecord);
        when(knowledgeBaseMapper.selectOne(any())).thenReturn(knowledgeBase(11L, 42L, false));
        ThreadContext.setCurrentUser(user(7L, false));

        BaseException exception = assertThrows(BaseException.class,
                () -> knowledgeBaseService.getReadableChatOrThrow("qa-record"));

        assertEquals(ErrorEnum.A_DATA_NOT_FOUND.getCode(), exception.getCode());
    }

    @Test
    void indexItemsRejectsNonOwnerBeforeTouchingIndexing() {
        when(knowledgeBaseMapper.getByItemUuid("item-1")).thenReturn(knowledgeBase(11L, 42L, false));
        ThreadContext.setCurrentUser(user(7L, false));

        BaseException exception = assertThrows(BaseException.class,
                () -> knowledgeBaseService.indexItems(List.of("item-1"), List.of("embedding")));

        assertEquals(ErrorEnum.A_USER_NOT_AUTH.getCode(), exception.getCode());
        verifyNoInteractions(stringRedisTemplate, kbDocumentService);
    }

    @Test
    void indexItemsAllowsOwner() {
        when(knowledgeBaseMapper.getByItemUuid("item-1")).thenReturn(knowledgeBase(11L, 42L, false));
        when(knowledgeBaseMapper.exists(any())).thenReturn(true);
        when(stringRedisTemplate.hasKey(anyString())).thenReturn(false);
        when(kbDocumentService.checkAndIndexing(any(), any(), any())).thenReturn(true);
        ThreadContext.setCurrentUser(user(42L, false));

        assertTrue(knowledgeBaseService.indexItems(List.of("item-1"), List.of("embedding")));
    }

    @Test
    void indexItemsAllowsAdmin() {
        when(knowledgeBaseMapper.getByItemUuid("item-1")).thenReturn(knowledgeBase(11L, 42L, false));
        when(stringRedisTemplate.hasKey(anyString())).thenReturn(false);
        when(kbDocumentService.checkAndIndexing(any(), any(), any())).thenReturn(true);
        ThreadContext.setCurrentUser(user(7L, true));

        assertTrue(knowledgeBaseService.indexItems(List.of("item-1"), List.of("embedding")));
    }

    @Test
    void explicitUserCheckAllowsOwnerAdminAndPublicReaders() {
        when(knowledgeBaseMapper.selectOne(any())).thenReturn(knowledgeBase(11L, 42L, false));

        assertDoesNotThrow(() -> knowledgeBaseService.checkReadPrivilege(user(42L, false), "private-kb"));
        assertDoesNotThrow(() -> knowledgeBaseService.checkReadPrivilege(user(7L, true), "private-kb"));

        when(knowledgeBaseMapper.selectOne(any())).thenReturn(knowledgeBase(11L, 42L, true));
        assertDoesNotThrow(() -> knowledgeBaseService.checkReadPrivilege(user(7L, false), "public-kb"));
    }

    @Test
    void explicitUserCheckRejectsNonOwnerAndAnonymous() {
        when(knowledgeBaseMapper.selectOne(any())).thenReturn(knowledgeBase(11L, 42L, false));

        BaseException nonOwner = assertThrows(BaseException.class,
                () -> knowledgeBaseService.checkReadPrivilege(user(7L, false), "private-kb"));
        assertEquals(ErrorEnum.A_DATA_NOT_FOUND.getCode(), nonOwner.getCode());

        BaseException anonymous = assertThrows(BaseException.class,
                () -> knowledgeBaseService.checkReadPrivilege(null, "private-kb"));
        assertEquals(ErrorEnum.A_DATA_NOT_FOUND.getCode(), anonymous.getCode());
    }

    private static KnowledgeBase knowledgeBase(Long id, Long ownerId, boolean isPublic) {
        KnowledgeBase knowledgeBase = new KnowledgeBase();
        knowledgeBase.setId(id);
        knowledgeBase.setUuid("kb");
        knowledgeBase.setOwnerId(ownerId);
        knowledgeBase.setIsPublic(isPublic);
        knowledgeBase.setIsDeleted(false);
        return knowledgeBase;
    }

    private static User user(Long id, boolean isAdmin) {
        User user = new User();
        user.setId(id);
        user.setIsAdmin(isAdmin);
        return user;
    }
}
