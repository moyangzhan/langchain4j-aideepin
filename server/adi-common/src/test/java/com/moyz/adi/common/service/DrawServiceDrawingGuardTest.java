package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.AbstractWrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.dto.CreateImageDto;
import com.moyz.adi.common.dto.GenerateImageReq;
import com.moyz.adi.common.entity.Draw;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.DrawMapper;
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
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * The drawing guard in {@code check()} — the one-drawing lock, the request rate limit and the
 * daily image quota — must hold at every entry that ends in a model call, not only
 * {@code createByPrompt}. This test pins the guard onto {@code generate} (shared by the
 * user endpoint and the external API) and onto {@code regenerate}, and pins that
 * {@code createByPrompt} no longer runs it a second time.
 */
class DrawServiceDrawingGuardTest {

    private static final long OWNER_ID = 42L;

    private DrawService drawService;
    private DrawMapper drawMapper;
    private DrawService self;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), Draw.class);
        drawService = new DrawService();
        drawMapper = mock(DrawMapper.class);
        self = mock(DrawService.class);
        ReflectionTestUtils.setField(drawService, "baseMapper", drawMapper);
        ReflectionTestUtils.setField(drawService, "entityClass", Draw.class);
        ReflectionTestUtils.setField(drawService, "self", self);

        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any()))
                .thenAnswer(invocation -> invocation.getArgument(0));
        when(messageSource.getMessage(any(String.class), any(), any(), any()))
                .thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
    }

    @AfterEach
    void tearDown() {
        ThreadContext.unload();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void regenerateRunsTheDrawingGuardBeforeTheModelCall() {
        when(drawMapper.selectOne(any())).thenAnswer(invocation -> {
            AbstractWrapper<?, ?, ?> query = invocation.getArgument(0);
            return query.getSqlSegment().contains("user_id") ? failedDrawOfOwner() : null;
        });
        ThreadContext.setCurrentUser(user(OWNER_ID, false));
        doThrow(new BaseException(ErrorEnum.B_DAILY_QUOTA_USED)).when(self).check(any());

        BaseException exception = assertThrows(BaseException.class,
                () -> drawService.regenerate("owner-draw"));

        assertEquals("B0006", exception.getCode());
        verify(self, never()).createFromRemote(any(), any());
    }

    @Test
    void generateRunsTheDrawingGuardBeforeAnythingIsInserted() {
        doThrow(new BaseException(ErrorEnum.B_DAILY_QUOTA_USED)).when(self).check(any());

        BaseException exception = assertThrows(BaseException.class,
                () -> drawService.generate(CreateImageDto.builder().build()));

        assertEquals("B0006", exception.getCode());
        verify(drawMapper, never()).insert(any(Draw.class));
    }

    @Test
    void createByPromptLeavesTheGuardToGenerate() {
        ThreadContext.setCurrentUser(user(OWNER_ID, false));

        drawService.createByPrompt(new GenerateImageReq());

        verify(self, never()).check(any());
        verify(self).generate(any(CreateImageDto.class));
    }

    private Draw failedDrawOfOwner() {
        Draw draw = new Draw();
        draw.setId(11L);
        draw.setUuid("owner-draw");
        draw.setUserId(OWNER_ID);
        draw.setProcessStatus(AdiConstant.GenerateImage.STATUS_FAIL);
        draw.setIsDeleted(false);
        draw.setAiModelName("some-model");
        draw.setPrompt("a cat");
        return draw;
    }

    private User user(Long id, boolean admin) {
        User user = new User();
        user.setId(id);
        user.setIsAdmin(admin);
        user.setName("user-" + id);
        return user;
    }
}
