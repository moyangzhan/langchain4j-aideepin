package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.dto.workflow.WfComponentReq;
import com.moyz.adi.common.dto.workflow.WfComponentSearchReq;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.interfaces.AbstractSearchEngineService;
import com.moyz.adi.common.mapper.WorkflowComponentMapper;
import com.moyz.adi.common.searchengine.SearchEngineServiceContext;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import com.moyz.adi.common.workflow.WfComponentNameEnum;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.context.MessageSource;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.context.support.StaticMessageSource;
import org.springframework.test.util.ReflectionTestUtils;
import tools.jackson.databind.node.ObjectNode;

import java.util.ArrayList;
import java.util.List;
import java.util.Locale;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 组件 componentConfig 的存取规则：保存 HTTP 请求组件时校验 acl_ 键并补齐默认值入库，更新未带 componentConfig 时保留库中原值，
 * 读取时返回补齐默认值后的有效值，未登录访客的列表不含 componentConfig。
 * <p>
 * Rules for storing and reading component componentConfig: saving the HTTP request component
 * validates the acl_ keys and persists them completed with defaults, an update without
 * componentConfig keeps the stored value, reads return effective values with defaults filled in,
 * and the list handed to an anonymous visitor carries no componentConfig.
 * </p>
 */
class WorkflowComponentServiceConfigTest {

    private static final String HTTP_REQUEST = WfComponentNameEnum.HTTP_REQUEST.getName();

    private static final String DEFAULTS = "{\"acl_request_scope\":\"public\",\"acl_allow_protocols\":[\"http\",\"https\"],"
            + "\"acl_allow_hosts\":[],\"acl_allow_ports\":[],\"acl_deny_hosts\":[],\"acl_deny_ports\":[]}";

    private WorkflowComponentMapper mapper;

    private WorkflowComponentMapper delegate;

    private WorkflowComponentService self;

    private WorkflowComponentService service;

    private WorkflowComponent stored;

    private AbstractSearchEngineService<?> previousSearcher;

    private GenericApplicationContext context;

    @BeforeEach
    void setup() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), WorkflowComponent.class);
        delegate = mock(WorkflowComponentMapper.class);
        mapper = MapperFixtures.proxy(WorkflowComponentMapper.class, delegate);
        self = mock(WorkflowComponentService.class);
        service = new WorkflowComponentService();
        ReflectionTestUtils.setField(service, "baseMapper", mapper);
        ReflectionTestUtils.setField(service, "entityClass", WorkflowComponent.class);
        ReflectionTestUtils.setField(service, "self", self);
        ThreadContext.setCurrentUser(user(true));
        AbstractSearchEngineService<?> google = mock(AbstractSearchEngineService.class);
        when(google.isEnabled()).thenReturn(true);
        previousSearcher = SearchEngineServiceContext.NAME_TO_SEARCHER.put(AdiConstant.SearchEngineName.GOOGLE, google);

        stored = component(15L, "http-request", HTTP_REQUEST, json("{\"acl_request_scope\":\"private\"}"));
        when(delegate.selectOne(any())).thenReturn(stored);
        when(delegate.insert(any(WorkflowComponent.class))).thenReturn(1);

        StaticMessageSource messages = new StaticMessageSource();
        messages.setUseCodeAsDefaultMessage(true);
        for (Locale locale : new Locale[]{Locale.ROOT, Locale.getDefault()}) {
            messages.addMessage("A_WF_COMPONENT_CONFIG_INVALID", locale, "invalid config: {0}");
        }
        context = new GenericApplicationContext();
        context.registerBean("messageSource", MessageSource.class, () -> messages);
        context.refresh();
        new SpringUtil().setApplicationContext(context);
    }

    @AfterEach
    void cleanup() {
        context.close();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
        ThreadContext.unload();
        SearchEngineServiceContext.NAME_TO_SEARCHER.remove(AdiConstant.SearchEngineName.GOOGLE);
        if (null != previousSearcher) {
            SearchEngineServiceContext.NAME_TO_SEARCHER.put(AdiConstant.SearchEngineName.GOOGLE, previousSearcher);
        }
    }

    @Test
    void updateWithoutConfigKeepsTheStoredOne() {
        service.addOrUpdate(request(HTTP_REQUEST, null));

        assertEquals(json("{\"acl_request_scope\":\"private\"}"), updated().getComponentConfig());
    }

    @Test
    void updateWithConfigStoresItCompletedWithDefaults() {
        service.addOrUpdate(request(HTTP_REQUEST,
                json("{\"acl_request_scope\":\"none\",\"acl_allow_hosts\":[\"api.example.com\"],\"foo\":1}")));

        WorkflowComponent update = updated();
        assertEquals(json("{\"acl_request_scope\":\"none\",\"acl_allow_protocols\":[\"http\",\"https\"],"
                + "\"acl_allow_hosts\":[\"api.example.com\"],\"acl_allow_ports\":[],\"acl_deny_hosts\":[],"
                + "\"acl_deny_ports\":[],\"foo\":1}"), update.getComponentConfig());
        assertEquals(json("{\"acl_request_scope\":\"private\"}"), stored.getComponentConfig());
        assertEquals(stored.getId(), update.getId());
        assertEquals("HTTP request", update.getTitle());
    }

    @Test
    void createStoresTheCompletePolicyOfTheHttpRequestComponent() {
        WfComponentReq req = request(HTTP_REQUEST, null);
        req.setUuid(null);

        WorkflowComponent created = service.addOrUpdate(req);

        verify(delegate).insert(created);
        assertEquals(json(DEFAULTS), created.getComponentConfig());
    }

    @Test
    void otherComponentsKeepTheirConfigAsSubmitted() {
        String answer = WfComponentNameEnum.LLM_ANSWER.getName();
        ObjectNode arbitrary = json("{\"acl_mode\":\"whatever\",\"foo\":\"bar\"}");

        assertEquals(arbitrary, service.addOrUpdate(request(answer, arbitrary)).getComponentConfig());
        assertEquals(arbitrary, updated().getComponentConfig());
        verify(delegate, never()).insert(any(WorkflowComponent.class));

        WfComponentReq create = request(answer, null);
        create.setUuid(null);

        assertEquals(json("{}"), service.addOrUpdate(create).getComponentConfig());
    }

    @Test
    void invalidConfigIsRejectedBeforeTheDatabaseIsTouched() {
        BaseException error = assertThrows(BaseException.class,
                () -> service.addOrUpdate(request(HTTP_REQUEST, json("{\"acl_request_scope\":\"whitelist\"}"))));

        assertEquals(ErrorEnum.A_WF_COMPONENT_CONFIG_INVALID.getCode(), error.getCode());
        verify(delegate, never()).updateById(any(WorkflowComponent.class));
        verify(delegate, never()).insert(any(WorkflowComponent.class));
    }

    @Test
    void loggedInUsersSeeEffectiveConfigWhileAnonymousVisitorsDoNot() {
        ThreadContext.setCurrentUser(user(false));
        WorkflowComponent cachedHttp = component(15L, "http-request", HTTP_REQUEST, json("{\"acl_request_scope\":\"private\"}"));
        WorkflowComponent cachedAnswer = component(16L, "answer", WfComponentNameEnum.LLM_ANSWER.getName(), json("{\"foo\":\"bar\"}"));
        when(self.getAllEnable()).thenReturn(List.of(cachedHttp, cachedAnswer));

        List<WorkflowComponent> mine = service.listForCurrentUser();

        assertEquals(json(DEFAULTS.replace("\"public\"", "\"private\"")), mine.get(0).getComponentConfig());
        assertEquals(json("{\"foo\":\"bar\"}"), mine.get(1).getComponentConfig());

        ThreadContext.unload();

        List<WorkflowComponent> anonymous = service.listForCurrentUser();

        assertNull(anonymous.get(0).getComponentConfig());
        assertNull(anonymous.get(1).getComponentConfig());
        assertEquals(json("{\"acl_request_scope\":\"private\"}"), cachedHttp.getComponentConfig());
        assertEquals(json("{\"foo\":\"bar\"}"), cachedAnswer.getComponentConfig());
    }

    @Test
    void searchReturnsEffectiveConfig() {
        WorkflowComponent cached = component(15L, "http-request", HTTP_REQUEST, json("{\"acl_request_scope\":\"private\"}"));
        Page<WorkflowComponent> page = new Page<>(1, 10);
        page.setRecords(new ArrayList<>(List.of(cached)));
        page.setTotal(1);
        when(delegate.selectPage(any(), any())).thenReturn(page);

        Page<WorkflowComponent> result = service.search(new WfComponentSearchReq(), 1, 10);

        assertEquals(json(DEFAULTS.replace("\"public\"", "\"private\"")), result.getRecords().get(0).getComponentConfig());
        assertEquals(json("{\"acl_request_scope\":\"private\"}"), cached.getComponentConfig());
    }

    private WorkflowComponent updated() {
        ArgumentCaptor<WorkflowComponent> captor = ArgumentCaptor.forClass(WorkflowComponent.class);
        verify(delegate).updateById(captor.capture());
        return captor.getValue();
    }

    private static WfComponentReq request(String name, ObjectNode config) {
        WfComponentReq req = new WfComponentReq();
        req.setUuid("http-request");
        req.setName(name);
        req.setTitle("HTTP request");
        req.setIsEnable(true);
        req.setDisplayOrder(10);
        req.setComponentConfig(config);
        return req;
    }

    private static WorkflowComponent component(long id, String uuid, String name, ObjectNode config) {
        WorkflowComponent component = new WorkflowComponent();
        component.setId(id);
        component.setUuid(uuid);
        component.setName(name);
        component.setTitle(name);
        component.setIsEnable(true);
        component.setComponentConfig(config);
        return component;
    }

    private static User user(boolean isAdmin) {
        User user = new User();
        user.setId(1L);
        user.setIsAdmin(isAdmin);
        return user;
    }

    private static ObjectNode json(String text) {
        return (ObjectNode) JsonUtil.toJsonNode(text);
    }
}
