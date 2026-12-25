package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.AbstractWrapper;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.dto.mcp.McpSearchReq;
import com.moyz.adi.common.entity.Mcp;
import com.moyz.adi.common.mapper.McpMapper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Pins the public MCP listing queries: they always carry the is_enable and is_deleted filters,
 * so disabled and deleted entries never reach the anonymous endpoints.
 */
class McpServicePublicListTest {

    private McpService mcpService;
    private McpMapper mcpMapper;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), Mcp.class);
        mcpService = new McpService();
        mcpMapper = mock(McpMapper.class);
        ReflectionTestUtils.setField(mcpService, "baseMapper", MapperFixtures.proxy(McpMapper.class, mcpMapper));
    }

    @Test
    void searchPublicFiltersEnabledAndLive() {
        when(mcpMapper.selectPage(any(), any())).thenAnswer(invocation -> invocation.getArgument(0));

        mcpService.searchPublic(McpSearchReq.builder().title("mcp").build(), 1, 10, false);

        ArgumentCaptor<Wrapper<Mcp>> captor = castWrapperCaptor();
        verify(mcpMapper).selectPage(any(), captor.capture());
        assertPins(captor.getValue());
    }

    @Test
    void listPublicByIdsFiltersEnabledAndLive() {
        mcpService.listPublicByIds(List.of(1L, 2L), false);

        ArgumentCaptor<Wrapper<Mcp>> captor = castWrapperCaptor();
        verify(mcpMapper).selectList(captor.capture());
        assertPins(captor.getValue());
    }

    @SuppressWarnings("unchecked")
    private static ArgumentCaptor<Wrapper<Mcp>> castWrapperCaptor() {
        return ArgumentCaptor.forClass((Class<Wrapper<Mcp>>) (Class<?>) Wrapper.class);
    }

    private static void assertPins(Wrapper<Mcp> wrapper) {
        String segment = wrapper.getSqlSegment().toLowerCase();
        assertTrue(segment.contains("is_enable"), "the is_enable pin is missing");
        assertTrue(segment.contains("is_deleted"), "the is_deleted pin is missing");
        @SuppressWarnings("unchecked")
        AbstractWrapper<Mcp, ?, ?> abstractWrapper = (AbstractWrapper<Mcp, ?, ?>) wrapper;
        assertTrue(abstractWrapper.getParamNameValuePairs().containsValue(Boolean.TRUE), "the enabled value is missing");
        assertTrue(abstractWrapper.getParamNameValuePairs().containsValue(Boolean.FALSE), "the live value is missing");
    }
}
