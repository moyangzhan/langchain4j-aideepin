package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.baomidou.mybatisplus.spring.service.impl.ServiceImpl;
import com.baomidou.mybatisplus.extension.toolkit.ChainWrappers;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.dto.workflow.WfComponentReq;
import com.moyz.adi.common.dto.workflow.WfComponentSearchReq;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.searchengine.SearchEngineServiceContext;
import com.moyz.adi.common.mapper.WorkflowComponentMapper;
import com.moyz.adi.common.util.PrivilegeUtil;
import com.moyz.adi.common.util.UuidUtil;
import com.moyz.adi.common.workflow.WfComponentConfigs;
import com.moyz.adi.common.workflow.WfComponentNameEnum;
import tools.jackson.databind.node.ObjectNode;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import org.springframework.beans.BeanUtils;
import org.springframework.cache.annotation.CacheEvict;
import org.springframework.cache.annotation.Cacheable;
import org.springframework.context.annotation.Lazy;
import org.springframework.stereotype.Service;

import java.util.List;

import static com.moyz.adi.common.cosntant.RedisKeyConstant.WORKFLOW_COMPONENTS;
import static com.moyz.adi.common.cosntant.RedisKeyConstant.WORKFLOW_COMPONENT_START_KEY;
import static com.moyz.adi.common.enums.ErrorEnum.C_WF_COMPONENT_DELETED_FAIL_BY_USED;

@Slf4j
@Service
public class WorkflowComponentService extends ServiceImpl<WorkflowComponentMapper, WorkflowComponent> {

    @Lazy
    @Resource
    private WorkflowComponentService self;

    /**
     * 新增或更新组件；componentConfig 由管理员维护，HTTP 请求组件的 acl_ 键会被校验并补齐默认值，
     * 更新时未传 componentConfig 则保留库中原值。
     * <p>
     * Adds or updates a component; componentConfig is maintained by administrators, the acl_ keys of the
     * HTTP request component are validated and completed with defaults, and an update that carries no
     * componentConfig keeps the stored value.
     * </p>
     */
    @CacheEvict(cacheNames = {WORKFLOW_COMPONENTS, WORKFLOW_COMPONENT_START_KEY})
    public WorkflowComponent addOrUpdate(WfComponentReq req) {
        WorkflowComponent wfComponent;
        if (StringUtils.isNotBlank(req.getUuid())) {
            wfComponent = PrivilegeUtil.checkAndGetByUuid(req.getUuid(), this.query(), ErrorEnum.A_WF_COMPONENT_NOT_FOUND);

            WorkflowComponent update = new WorkflowComponent();
            BeanUtils.copyProperties(req, update, "id", "uuid");
            update.setId(wfComponent.getId());
            update.setName(req.getName());
            update.setTitle(req.getTitle());
            update.setRemark(req.getRemark());
            update.setIsEnable(req.getIsEnable());
            update.setDisplayOrder(req.getDisplayOrder());
            update.setComponentConfig(null == req.getComponentConfig() ? wfComponent.getComponentConfig()
                    : WfComponentConfigs.normalizeForSave(req.getName(), req.getComponentConfig()));
            this.baseMapper.updateById(update);

            return update;
        } else {
            ObjectNode componentConfig = WfComponentConfigs.normalizeForSave(req.getName(), req.getComponentConfig());
            wfComponent = new WorkflowComponent();
            BeanUtils.copyProperties(req, wfComponent, "id", "uuid");
            wfComponent.setUuid(UuidUtil.createShort());
            wfComponent.setComponentConfig(componentConfig);
            this.baseMapper.insert(wfComponent);

            return wfComponent;
        }
    }

    @CacheEvict(cacheNames = {WORKFLOW_COMPONENTS, WORKFLOW_COMPONENT_START_KEY})
    public void enable(String uuid, Boolean isEnable) {
        WorkflowComponent wfComponent = PrivilegeUtil.checkAndGetByUuid(uuid, this.query(), ErrorEnum.A_WF_COMPONENT_NOT_FOUND);
        WorkflowComponent update = new WorkflowComponent();
        update.setIsEnable(isEnable);
        update.setId(wfComponent.getId());
        this.baseMapper.updateById(update);
    }

    @CacheEvict(cacheNames = {WORKFLOW_COMPONENTS, WORKFLOW_COMPONENT_START_KEY})
    public void deleteByUuid(String uuid) {
        Integer refNodeCount = baseMapper.countRefNodes(uuid);
        if (refNodeCount > 0) {
            throw new BaseException(C_WF_COMPONENT_DELETED_FAIL_BY_USED);
        } else {
            PrivilegeUtil.checkAndDelete(uuid, this.query(), ChainWrappers.updateChain(baseMapper), ErrorEnum.A_WF_COMPONENT_NOT_FOUND);
        }
    }

    /**
     * 分页搜索组件，返回的 componentConfig 已补齐默认值。
     * <p>
     * Searches components by page; the returned componentConfig carries defaults filled in.
     * </p>
     */
    public Page<WorkflowComponent> search(WfComponentSearchReq searchReq, Integer currentPage, Integer pageSize) {
        LambdaQueryWrapper<WorkflowComponent> wrapper = new LambdaQueryWrapper<>();
        wrapper.eq(WorkflowComponent::getIsDeleted, false);
        wrapper.eq(null != searchReq.getIsEnable(), WorkflowComponent::getIsEnable, searchReq.getIsEnable());
        wrapper.like(StringUtils.isNotBlank(searchReq.getTitle()), WorkflowComponent::getTitle, searchReq.getTitle());
        wrapper.orderByAsc(List.of(WorkflowComponent::getDisplayOrder, WorkflowComponent::getId));
        Page<WorkflowComponent> page = baseMapper.selectPage(new Page<>(currentPage, pageSize), wrapper);
        page.setRecords(page.getRecords().stream().map(component -> copyForDisplay(component, true)).toList());
        return page;
    }

    @Cacheable(cacheNames = WORKFLOW_COMPONENTS)
    public List<WorkflowComponent> getAllEnable() {
        return ChainWrappers.lambdaQueryChain(baseMapper)
                .eq(WorkflowComponent::getIsEnable, true)
                .eq(WorkflowComponent::getIsDeleted, false)
                .orderByAsc(List.of(WorkflowComponent::getDisplayOrder, WorkflowComponent::getId))
                .list();
    }

    public List<WorkflowComponent> listAvailable() {
        List<WorkflowComponent> components = self.getAllEnable();
        boolean googleEnabled = SearchEngineServiceContext.getService(AdiConstant.SearchEngineName.GOOGLE).isEnabled();
        if (!googleEnabled) {
            return components.stream()
                    .filter(c -> !WfComponentNameEnum.GOOGLE_SEARCH.getName().equals(c.getName()))
                    .toList();
        }
        return components;
    }

    /**
     * 返回当前调用方可见的组件列表；登录用户拿到补齐默认值后的 componentConfig，
     * 未登录访客的列表不含 componentConfig。
     * <p>
     * Returns the components visible to the caller; a logged-in user gets the componentConfig with
     * defaults filled in, an anonymous visitor gets a list without componentConfig.
     * </p>
     */
    public List<WorkflowComponent> listForCurrentUser() {
        boolean loggedIn = null != ThreadContext.getCurrentUser();
        return listAvailable().stream()
                .map(component -> copyForDisplay(component, loggedIn))
                .toList();
    }

    private static WorkflowComponent copyForDisplay(WorkflowComponent source, boolean includeComponentConfig) {
        WorkflowComponent copy = new WorkflowComponent();
        BeanUtils.copyProperties(source, copy);
        copy.setComponentConfig(includeComponentConfig ? WfComponentConfigs.withDefaults(source.getName(), source.getComponentConfig()) : null);
        return copy;
    }

    @Cacheable(cacheNames = WORKFLOW_COMPONENT_START_KEY)
    public WorkflowComponent getStartComponent() {
        List<WorkflowComponent> components = self.getAllEnable();
        return components.stream()
                .filter(component -> WfComponentNameEnum.START.getName().equals(component.getName()))
                .findFirst()
                .orElseThrow(() -> new BaseException(ErrorEnum.B_WF_NODE_DEFINITION_NOT_FOUND));
    }

    public WorkflowComponent getComponent(Long id) {
        List<WorkflowComponent> components = self.getAllEnable();
        return components.stream()
                .filter(component -> component.getId().equals(id))
                .findFirst()
                .orElseThrow(() -> new BaseException(ErrorEnum.B_WF_NODE_DEFINITION_NOT_FOUND));
    }
}
