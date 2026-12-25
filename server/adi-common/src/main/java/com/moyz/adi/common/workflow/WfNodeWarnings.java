package com.moyz.adi.common.workflow;

import com.moyz.adi.common.dto.workflow.WfNodeDto;
import com.moyz.adi.common.dto.workflow.WfNodeWarning;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.workflow.node.google.GoogleNode;
import com.moyz.adi.common.workflow.node.httprequest.HttpRequestNode;
import com.moyz.adi.common.workflow.node.knowledgeretrieval.KnowledgeRetrievalNode;
import com.moyz.adi.common.workflow.node.mailsender.MailSendNode;
import lombok.extern.slf4j.Slf4j;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.Collectors;

/**
 * Node warnings raised when a workflow is saved:
 * returns the nodes whose component policy will refuse them at run time,
 * or whose referenced knowledge base the saver cannot read.
 * Never blocks the save, and a check that throws produces no warning.
 */
@Slf4j
public final class WfNodeWarnings {

    private WfNodeWarnings() {
    }

    /**
     * Runs the save-time check on every node and returns the nodes with a warning.
     * Nodes whose component is disabled or deleted are skipped.
     *
     * @param user the saver, or null to run only the checks that need no identity
     */
    public static List<WfNodeWarning> checkAllOnSave(List<WfNodeDto> nodes, List<WorkflowComponent> enabledComponents, User user) {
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
                warning = checkOnSave(component, node, user);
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

    private static WfNodeWarning checkOnSave(WorkflowComponent component, WfNodeDto node, User user) {
        WfComponentNameEnum name = WfComponentNameEnum.getByName(component.getName());
        if (null == name) {
            return null;
        }
        WfNodeWarning warning = switch (name) {
            case HTTP_REQUEST -> HttpRequestNode.checkOnSave(node.getNodeConfig(), component.getComponentConfig());
            case KNOWLEDGE_RETRIEVER -> null == user ? null : KnowledgeRetrievalNode.checkOnSave(node.getNodeConfig(), user);
            case GOOGLE_SEARCH -> GoogleNode.checkOnSave();
            case MAIL_SEND -> MailSendNode.checkOnSave(node.getNodeConfig(), component.getComponentConfig());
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
