package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.spring.service.impl.ServiceImpl;
import com.baomidou.mybatisplus.extension.toolkit.ChainWrappers;
import com.moyz.adi.common.dto.workflow.WfEdgeReq;
import com.moyz.adi.common.entity.WorkflowEdge;
import com.moyz.adi.common.mapper.WorkflowEdgeMapper;
import com.moyz.adi.common.util.MPPageUtil;
import com.moyz.adi.common.util.UuidUtil;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.collections4.CollectionUtils;
import org.springframework.beans.BeanUtils;
import org.springframework.context.annotation.Lazy;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.List;

@Slf4j
@Service
public class WorkflowEdgeService extends ServiceImpl<WorkflowEdgeMapper, WorkflowEdge> {

    @Lazy
    @Resource
    private WorkflowEdgeService self;

    public List<WfEdgeReq> listDtoByWfId(long workflowId) {
        List<WorkflowEdge> edges = ChainWrappers.lambdaQueryChain(baseMapper)
                .eq(WorkflowEdge::getWorkflowId, workflowId)
                .eq(WorkflowEdge::getIsDeleted, false)
                .list();
        return MPPageUtil.convertToList(edges, WfEdgeReq.class);
    }

    /**
     * Saves a workflow's edges; the row to update is selected by workflow id and uuid,
     * and a client-supplied id is ignored.
     */
    @Transactional
    public void createOrUpdateEdges(Long workflowId, List<WfEdgeReq> edges) {
        for (WfEdgeReq edge : edges) {
            WorkflowEdge newOne = new WorkflowEdge();
            BeanUtils.copyProperties(edge, newOne, "id");
            newOne.setWorkflowId(workflowId);

            WorkflowEdge old = self.getByUuid(workflowId, edge.getUuid());
            if (null != old) {
                newOne.setId(old.getId());
                log.info("Updating edge, id:{}, uuid:{}, source:{}, sourceHandle:{}, target:{}",
                        old.getId(), edge.getUuid(), edge.getSourceNodeUuid(), edge.getSourceHandle(), edge.getTargetNodeUuid());
            } else {
                log.info("Adding edge, uuid:{}, source:{}, sourceHandle:{}, target:{}",
                        edge.getUuid(), edge.getSourceNodeUuid(), edge.getSourceHandle(), edge.getTargetNodeUuid());
            }
            self.saveOrUpdate(newOne);
        }
    }

    public List<WorkflowEdge> listByWorkflowId(Long workflowId) {
        return ChainWrappers.lambdaQueryChain(baseMapper)
                .eq(WorkflowEdge::getWorkflowId, workflowId)
                .eq(WorkflowEdge::getIsDeleted, false)
                .list();
    }

    public List<WorkflowEdge> copyByWorkflowId(long workflowId, long targetWorkflow) {
        List<WorkflowEdge> result = new ArrayList<>();
        self.listByWorkflowId(workflowId).forEach(edge -> {
            result.add(self.copyEdge(targetWorkflow, edge));
        });
        return result;
    }

    public WorkflowEdge copyEdge(long targetWorkflow, WorkflowEdge sourceEdge) {
        WorkflowEdge newEdge = new WorkflowEdge();
        BeanUtils.copyProperties(sourceEdge, newEdge, "id", "uuid", "createTime", "updateTime");
        newEdge.setUuid(UuidUtil.createShort());
        newEdge.setWorkflowId(targetWorkflow);
        baseMapper.insert(newEdge);
        return getById(newEdge.getId());
    }

    @Transactional
    public void deleteEdges(Long workflowId, List<String> uuids) {
        if (CollectionUtils.isEmpty(uuids)) {
            return;
        }
        for (String uuid : uuids) {
            WorkflowEdge old = self.getByUuid(workflowId, uuid);
            if (null == old) {
                continue;
            }
            ChainWrappers.lambdaUpdateChain(baseMapper)
                    .eq(WorkflowEdge::getWorkflowId, workflowId)
                    .eq(WorkflowEdge::getUuid, uuid)
                    .set(WorkflowEdge::getIsDeleted, true)
                    .update();
        }
    }

    public WorkflowEdge getByUuid(long workflowId, String uuid) {
        return ChainWrappers.lambdaQueryChain(baseMapper)
                .eq(WorkflowEdge::getWorkflowId, workflowId)
                .eq(WorkflowEdge::getUuid, uuid)
                .eq(WorkflowEdge::getIsDeleted, false)
                .last("limit 1")
                .one();
    }
}
