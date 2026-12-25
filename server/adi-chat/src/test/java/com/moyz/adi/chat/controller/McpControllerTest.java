package com.moyz.adi.chat.controller;

import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.moyz.adi.common.dto.mcp.McpListReq;
import com.moyz.adi.common.dto.mcp.McpSearchReq;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.service.McpService;
import com.moyz.adi.common.util.SpringUtil;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;
import java.util.stream.LongStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Pins the public MCP endpoints to the enabled-only service methods: the anonymous endpoints
 * must not fall back to the unrestricted listing.
 */
class McpControllerTest {

    private McpController controller;
    private McpService mcpService;

    @BeforeEach
    void setUp() {
        controller = new McpController();
        mcpService = mock(McpService.class);
        ReflectionTestUtils.setField(controller, "mcpService", mcpService);
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any())).thenAnswer(invocation -> invocation.getArgument(0));
        when(messageSource.getMessage(any(String.class), any(), any(), any())).thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
    }

    @AfterEach
    void tearDown() {
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void searchGoesThroughThePublicMethod() {
        when(mcpService.searchPublic(any(McpSearchReq.class), any(), any(), anyBoolean())).thenReturn(new Page<>());

        controller.search("mcp", 1, 20);

        verify(mcpService).searchPublic(any(McpSearchReq.class), eq(1), eq(20), eq(false));
        verify(mcpService, never()).search(any(), any(), any(), anyBoolean());
    }

    @Test
    void listGoesThroughThePublicMethod() {
        when(mcpService.listPublicByIds(any(), anyBoolean())).thenReturn(List.of());

        McpListReq req = new McpListReq();
        req.setIds(List.of(1L, 2L));

        controller.list(req);

        verify(mcpService).listPublicByIds(List.of(1L, 2L), false);
        verify(mcpService, never()).listByIds(any(), anyBoolean());
    }

    @Test
    void oversizedIdListIsRejected() {
        McpListReq req = new McpListReq();
        req.setIds(LongStream.rangeClosed(1, 1001).boxed().toList());

        BaseException exception = assertThrows(BaseException.class, () -> controller.list(req));

        assertEquals(ErrorEnum.A_PARAMS_INVALID_BY_.getCode(), exception.getCode());
    }
}
