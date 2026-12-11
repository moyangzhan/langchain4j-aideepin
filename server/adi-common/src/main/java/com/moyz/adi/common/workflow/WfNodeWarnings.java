package com.moyz.adi.common.workflow;

import com.moyz.adi.common.dto.workflow.WfNodeDto;
import com.moyz.adi.common.dto.workflow.WfNodeWarning;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.workflow.node.httprequest.HttpRequestNode;
import lombok.extern.slf4j.Slf4j;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.Collectors;

/**
 * 保存工作流时的节点提醒：返回运行时会被组件访问策略拒绝的节点，不阻止保存；如果检查时出错则按无提醒处理。
 * <p>
 * Node warnings raised when a workflow is saved: returns the nodes the component policy will
 * refuse at run time. Never blocks the save, and a check that throws produces no warning.
 * </p>
 */
@Slf4j
public final class WfNodeWarnings {

    private WfNodeWarnings() {
    }

    /**
     * 逐个节点做保存时的静态检查，返回需要提醒的节点；组件未启用或已删除的节点跳过。
     * <p>
     * Runs the save-time check on every node and returns those worth a warning. Nodes whose
     * component is disabled or deleted are skipped.
     * </p>
     */
    public static List<WfNodeWarning> checkAll(List<WfNodeDto> nodes, List<WorkflowComponent> enabledComponents) {
        if (null == nodes || nodes.isEmpty()) {
            return List.of();
        }
        Map<Long, WorkflowComponent> components = enabledComponents.stream()
                .collect(Collectors.toMap(WorkflowComponent::getId, Function.identity(), (first, second) -> first));
        List<WfNodeWarning> warnings = new ArrayList<>();
        for (WfNodeDto node : nodes) {
            WorkflowComponent component = components.get(node.getWorkflowComponentId());
            if (null == component) {
                continue;
            }
            WfNodeWarning warning;
            try {
                warning = check(component, node);
            } catch (RuntimeException e) {
                log.warn("Save-time check failed, node uuid:{}, title:{}", node.getUuid(), node.getTitle(), e);
                continue;
            }
            if (null != warning) {
                warnings.add(warning);
            }
        }
        return warnings;
    }

    private static WfNodeWarning check(WorkflowComponent component, WfNodeDto node) {
        WfComponentNameEnum name = WfComponentNameEnum.getByName(component.getName());
        if (null == name) {
            return null;
        }
        WfNodeWarning warning = switch (name) {
            case HTTP_REQUEST -> HttpRequestNode.checkOnSave(node.getNodeConfig(), component.getComponentConfig());
            // TODO: Add validation for remaining component types
            default -> null;
        };
        if (null != warning) {
            warning.setNodeUuid(node.getUuid());
            warning.setNodeTitle(node.getTitle());
        }
        return warning;
    }
}
