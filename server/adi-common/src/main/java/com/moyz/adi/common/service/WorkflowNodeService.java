package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.spring.service.impl.ServiceImpl;
import com.baomidou.mybatisplus.extension.toolkit.ChainWrappers;
import tools.jackson.databind.node.ObjectNode;
import com.moyz.adi.common.base.NodeInputConfigTypeHandler;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.credential.CredentialCipher;
import com.moyz.adi.common.credential.CredentialChangeMonitor;
import com.moyz.adi.common.dto.workflow.WfNodeDto;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.Workflow;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.enums.WfIODataTypeEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.WorkflowNodeMapper;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.MPPageUtil;
import com.moyz.adi.common.util.UuidUtil;
import com.moyz.adi.common.workflow.WfComponentNameEnum;
import com.moyz.adi.common.workflow.WfNodeInputConfig;
import com.moyz.adi.common.workflow.def.WfNodeIOText;
import com.moyz.adi.common.workflow.node.httprequest.HttpRequestNode;
import com.moyz.adi.common.workflow.node.knowledgeretrieval.KnowledgeRetrievalNode;
import com.moyz.adi.common.workflow.node.mailsender.MailSendNode;
import com.moyz.adi.common.workflow.node.mailsender.MailSendNodeConfig;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.springframework.beans.BeanUtils;
import org.springframework.context.annotation.Lazy;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

@Slf4j
@Service
public class WorkflowNodeService extends ServiceImpl<WorkflowNodeMapper, WorkflowNode> {

    @Lazy
    @Resource
    private WorkflowNodeService self;

    @Resource
    private WorkflowComponentService workflowComponentService;

    @Resource
    private KnowledgeBaseService knowledgeBaseService;

    public WorkflowNode getStartNode(long workflowId) {
        return baseMapper.getStartNode(workflowId);
    }

    public List<WfNodeDto> listDtoByWfId(long workflowId) {
        return listDtoByWfId(workflowId, true);
    }

    public List<WfNodeDto> listDtoByWfId(long workflowId, boolean includeInaccessibleValues) {
        List<WorkflowNode> workflowNodeList = ChainWrappers.lambdaQueryChain(baseMapper)
                .eq(WorkflowNode::getWorkflowId, workflowId)
                .eq(WorkflowNode::getIsDeleted, false)
                .list();
        if (includeInaccessibleValues) {
            workflowNodeList.forEach(this::checkAndDecrypt);
        } else {
            workflowNodeList.forEach(node -> node.setNodeConfig(withoutInaccessibleValues(node, null).nodeConfig()));
        }
        return MPPageUtil.convertToList(workflowNodeList, WfNodeDto.class, (source, target) -> {
            target.setInputConfig((ObjectNode) JsonUtil.classToJsonNode(source.getInputConfig()));
            return target;
        });
    }

    public WorkflowNode getByUuid(long workflowId, String uuid) {
        WorkflowNode node = ChainWrappers.lambdaQueryChain(baseMapper)
                .eq(WorkflowNode::getWorkflowId, workflowId)
                .eq(WorkflowNode::getUuid, uuid)
                .eq(WorkflowNode::getIsDeleted, false)
                .last("limit 1")
                .one();
        checkAndDecrypt(node);
        return node;
    }

    public List<WorkflowNode> listByWorkflowId(Long workflowId) {
        List<WorkflowNode> list = ChainWrappers.lambdaQueryChain(baseMapper)
                .eq(WorkflowNode::getWorkflowId, workflowId)
                .eq(WorkflowNode::getIsDeleted, false)
                .list();
        list.forEach(this::checkAndDecrypt);
        return list;
    }

    /**
     * A node whose inaccessible values were cleared during a copy:
     * the source node title and the component whose clearing rule fired,
     * so the copy response can name the matching reason.
     */
    public record ClearedInaccessibleValue(String nodeTitle, WfComponentNameEnum componentName) {
    }

    /**
     * Result of a copy: the copied nodes, and the nodes whose inaccessible values were cleared,
     * keyed by source uuid.
     */
    public record CopyResult(List<WorkflowNode> nodes, Map<String, ClearedInaccessibleValue> clearedInaccessibleValues) {
    }

    public CopyResult copyByWorkflowId(long workflowId, long targetWorkflowId, boolean includeInaccessibleValues) {
        return copyByWorkflowId(workflowId, targetWorkflowId, includeInaccessibleValues, ThreadContext.getCurrentUser());
    }

    public CopyResult copyByWorkflowId(long workflowId, long targetWorkflowId, boolean includeInaccessibleValues, User copier) {
        List<WorkflowNode> result = new ArrayList<>();
        Map<String, ClearedInaccessibleValue> clearedInaccessibleValues = new HashMap<>();
        ChainWrappers.lambdaQueryChain(baseMapper)
                .eq(WorkflowNode::getWorkflowId, workflowId)
                .eq(WorkflowNode::getIsDeleted, false)
                .list()
                .forEach(node -> result.add(copyNode(targetWorkflowId, node, includeInaccessibleValues, clearedInaccessibleValues, copier)));
        return new CopyResult(result, clearedInaccessibleValues);
    }

    private WorkflowNode copyNode(Long targetWorkflowId, WorkflowNode sourceNode, boolean includeInaccessibleValues,
                                  Map<String, ClearedInaccessibleValue> clearedInaccessibleValues, User copier) {
        WorkflowNode newNode = new WorkflowNode();
        BeanUtils.copyProperties(sourceNode, newNode, "id", "createTime", "updateTime");
        newNode.setWorkflowId(targetWorkflowId);
        if (!includeInaccessibleValues) {
            SanitizedConfig sanitized = withoutInaccessibleValues(sourceNode, copier);
            newNode.setNodeConfig(sanitized.nodeConfig());
            if (null != sanitized.clearedComponent()) {
                clearedInaccessibleValues.put(sourceNode.getUuid(),
                        new ClearedInaccessibleValue(sourceNode.getTitle(), sanitized.clearedComponent()));
            }
        }
        baseMapper.insert(newNode);

        return ChainWrappers.lambdaQueryChain(baseMapper)
                .eq(WorkflowNode::getWorkflowId, targetWorkflowId)
                .eq(WorkflowNode::getUuid, newNode.getUuid())
                .eq(WorkflowNode::getIsDeleted, false)
                .last("limit 1")
                .one();
    }

    @Transactional
    public void createOrUpdateNodes(Long workflowId, List<WfNodeDto> nodes) {
        for (WfNodeDto node : nodes) {
            WorkflowNode newOrUpdate = new WorkflowNode();
            BeanUtils.copyProperties(node, newOrUpdate, "inputConfig");
            newOrUpdate.setInputConfig(NodeInputConfigTypeHandler.createNodeInputConfig(node.getInputConfig()));
            newOrUpdate.setWorkflowId(workflowId);
            checkAndEncrypt(newOrUpdate);
            WorkflowNode old = self.getByUuid(workflowId, node.getUuid());
            if (null != old) {
                if (!old.getWorkflowId().equals(node.getWorkflowId())) {
                    log.error("Node does not belong to specified workflow, save failed, workflowId:{}, old workflowId:{}, new workflowId:{}, node uuid:{}, title:{}",
                            workflowId, old.getWorkflowId(), node.getWorkflowId(), node.getUuid(), node.getTitle());
                    throw new BaseException(ErrorEnum.A_PARAMS_ERROR);
                }
                log.info("Updating node, uuid:{}, title:{}", node.getUuid(), node.getTitle());
            } else {
                log.info("Adding node, uuid:{}, title:{}", node.getUuid(), node.getTitle());
                newOrUpdate.setId(null);
            }
            self.saveOrUpdate(newOrUpdate);
        }
    }

    private void checkAndEncrypt(WorkflowNode workflowNode) {
        WorkflowComponent component = workflowComponentService.getAllEnable()
                .stream()
                .filter(item -> item.getId().equals(workflowNode.getWorkflowComponentId()))
                .findFirst()
                .orElse(null);
        if (null == component) {
            log.warn("Component is missing or disabled, skip encryption, uuid:{}, title:{}",
                    workflowNode.getUuid(), workflowNode.getTitle());
            return;
        }
        if (component.getName().equals(WfComponentNameEnum.MAIL_SEND.getName())) {

//Encryption (currently only at database layer, frontend-backend encryption TBD)
            //加密（目前暂时只在数据库层做加密，前后端交互时数据加解密待定）
            MailSendNodeConfig mailSendNodeConfig = JsonUtil.fromJson(workflowNode.getNodeConfig(), MailSendNodeConfig.class);
            if (null != mailSendNodeConfig && null != mailSendNodeConfig.getSender() && null != mailSendNodeConfig.getSender().getPassword()) {
                String password = mailSendNodeConfig.getSender().getPassword();
                if (StringUtils.isBlank(password) && hasUndecryptableStoredPassword(workflowNode)) {
                    throw new BaseException(ErrorEnum.A_CREDENTIAL_DECRYPT_FAILED_REFILL);
                }
                String encrypt = CredentialCipher.encryptIfNeeded(password);
                mailSendNodeConfig.getSender().setPassword(encrypt);
                workflowNode.setNodeConfig((ObjectNode) JsonUtil.classToJsonNode(mailSendNodeConfig));
            }
        }
    }

    /**
     * True when the stored row for this node carries a mail password that fails to decrypt
     * under the active key; saving a blank password would erase it.
     */
    private boolean hasUndecryptableStoredPassword(WorkflowNode incoming) {
        if (null == incoming.getId() || null == incoming.getWorkflowId()) {
            return false;
        }
        WorkflowNode stored = ChainWrappers.lambdaQueryChain(baseMapper)
                .eq(WorkflowNode::getId, incoming.getId())
                .eq(WorkflowNode::getWorkflowId, incoming.getWorkflowId())
                .eq(WorkflowNode::getIsDeleted, false)
                .last("limit 1")
                .one();
        if (null == stored || null == stored.getNodeConfig()) {
            return false;
        }
        MailSendNodeConfig storedConfig = JsonUtil.fromJson(stored.getNodeConfig(), MailSendNodeConfig.class);
        if (null == storedConfig || null == storedConfig.getSender()) {
            return false;
        }
        String storedPassword = storedConfig.getSender().getPassword();
        if (StringUtils.isBlank(storedPassword)) {
            return false;
        }
        try {
            CredentialCipher.decrypt(storedPassword);
            return false;
        } catch (Exception e) {
            return true;
        }
    }

    private void checkAndDecrypt(WorkflowNode workflowNode) {
        if (null == workflowNode) {
            log.warn("Node does not exist");
            return;
        }
        WorkflowComponent component = workflowComponentService.getAllEnable()
                .stream()
                .filter(item -> item.getId().equals(workflowNode.getWorkflowComponentId()))
                .findFirst()
                .orElse(null);
        if (null == component) {
            log.warn("Component is missing or disabled, skip decryption, uuid:{}, title:{}",
                    workflowNode.getUuid(), workflowNode.getTitle());
            return;
        }
        if (component.getName().equals(WfComponentNameEnum.MAIL_SEND.getName())) {
            MailSendNodeConfig mailSendNodeConfig = JsonUtil.fromJson(workflowNode.getNodeConfig(), MailSendNodeConfig.class);
            if (null != mailSendNodeConfig && null != mailSendNodeConfig.getSender() && null != mailSendNodeConfig.getSender().getPassword()) {
                String password = mailSendNodeConfig.getSender().getPassword();
                if (StringUtils.isNotBlank(password)) {
                    try {
                        String decrypt = CredentialCipher.decrypt(password);
                        mailSendNodeConfig.getSender().setPassword(decrypt);
                    } catch (Exception e) {
                        log.warn("Mail password is not decryptable, keep the stored value, uuid:{}",
                                workflowNode.getUuid(), e);
                        CredentialChangeMonitor.notifyDecryptFailure();
                    }
                }
                workflowNode.setNodeConfig((ObjectNode) JsonUtil.classToJsonNode(mailSendNodeConfig));
            }
        }
    }

    /**
     * The cleared node config, and the component whose clearing rule fired;
     * null when nothing was cleared.
     */
    private record SanitizedConfig(ObjectNode nodeConfig, WfComponentNameEnum clearedComponent) {
    }

    /**
     * Returns a copy of the node config without the values the reader has no access to;
     * the argument is left untouched.
     * A node whose component no longer exists gets an empty node config.
     * A null reader clears only the sensitive values each node type declares;
     * with a reader, references to knowledge bases the reader cannot read are cleared as well.
     * A component name missing from {@link WfComponentNameEnum} leaves the config untouched;
     * a node type carrying values external users must not see needs a clearing case in the switch.
     *
     * @param reader the copier, or null to clear sensitive values only
     */
    private SanitizedConfig withoutInaccessibleValues(WorkflowNode node, User reader) {
        String componentName = componentName(node.getWorkflowComponentId());
        if (null == componentName) {
            return new SanitizedConfig(JsonUtil.createObjectNode(), null);
        }
        ObjectNode nodeConfig = null == node.getNodeConfig()
                ? JsonUtil.createObjectNode()
                : node.getNodeConfig().deepCopy();
        WfComponentNameEnum name = WfComponentNameEnum.getByName(componentName);
        if (null == name) {
            return new SanitizedConfig(nodeConfig, null);
        }
        WfComponentNameEnum clearedComponent = switch (name) {
            case MAIL_SEND -> MailSendNode.clearSensitiveValues(nodeConfig) ? name : null;
            case HTTP_REQUEST -> HttpRequestNode.clearSensitiveValues(nodeConfig) ? name : null;
            case KNOWLEDGE_RETRIEVER -> null != reader && clearUnreadableKnowledgeBase(nodeConfig, reader) ? name : null;
            default -> null;
        };
        return new SanitizedConfig(nodeConfig, clearedComponent);
    }

    /**
     * Clears the knowledge base the node references when the reader cannot read it.
     * A missing knowledge base and one the reader cannot read lead to the same result.
     *
     * @return true when a knowledge base was cleared
     */
    private boolean clearUnreadableKnowledgeBase(ObjectNode nodeConfig, User reader) {
        String kbUuid = KnowledgeRetrievalNode.knowledgeBaseUuid(nodeConfig);
        if (StringUtils.isBlank(kbUuid)) {
            return false;
        }
        try {
            knowledgeBaseService.checkReadPrivilege(reader, kbUuid);
            return false;
        } catch (BaseException e) {
            return KnowledgeRetrievalNode.clearKnowledgeBase(nodeConfig);
        }
    }

    /**
     * Returns the name of a node's component, disabled components included,
     * or null when the component does not exist.
     */
    private String componentName(Long componentId) {
        WorkflowComponent component = workflowComponentService.getAllEnable().stream()
                .filter(item -> item.getId().equals(componentId))
                .findFirst()
                .orElse(null);
        if (null != component) {
            return component.getName();
        }
        component = workflowComponentService.getById(componentId);
        return null == component ? null : component.getName();
    }

    @Transactional
    public void deleteNodes(Long workflowId, List<String> uuids) {
        if (CollectionUtils.isEmpty(uuids)) {
            return;
        }
        for (String uuid : uuids) {
            WorkflowNode old = self.getByUuid(workflowId, uuid);
            if (null == old) {
                continue;
            }
            if (!old.getWorkflowId().equals(workflowId)) {
                log.error("Node does not belong to specified workflow, delete failed, workflowId:{}, node workflowId:{}", workflowId, workflowId);
                throw new BaseException(ErrorEnum.A_PARAMS_ERROR);
            }
            if (workflowComponentService.getStartComponent().getId().equals(old.getWorkflowComponentId())) {
                log.warn("Start node cannot be deleted, uuid:{}", old.getUuid());
                continue;
            }
            ChainWrappers.lambdaUpdateChain(baseMapper)
                    .eq(WorkflowNode::getWorkflowId, workflowId)
                    .eq(WorkflowNode::getUuid, uuid)
                    .set(WorkflowNode::getIsDeleted, true)
                    .update();
        }

    }

    /**
     * user_inputs:
     * [
     * {
     * "uuid": "12bc919774aa4e779d97e3dd9c836e11",
     * "name": "var_user_input",
     * "title": "用户输入",
     * "type": 1,
     * "required": true,
     * "max_length": 1000
     * }
     * ]
     *
     * @param workflow 工作流定义
     */
    public WorkflowNode createStartNode(Workflow workflow) {
        String locale = ThreadContext.getCurrentUser() != null ? ThreadContext.getCurrentUser().getLocale() : "";
        String startNodeTitle = (locale != null && locale.startsWith("zh")) ? "开始" : "Start";
        String userInputTitle = (locale != null && locale.startsWith("zh")) ? "用户输入" : "User Input";
        WfNodeIOText wfNodeIOText = WfNodeIOText.builder()
                .uuid(UuidUtil.createShort())
                .type(WfIODataTypeEnum.TEXT.getValue())
                .name("var_user_input")
                .title(userInputTitle)
                .required(false)
                .maxLength(1000)
                .build();
        WfNodeInputConfig nodeInputConfig = new WfNodeInputConfig();
        nodeInputConfig.setUserInputs(List.of(wfNodeIOText));
        nodeInputConfig.setRefInputs(new ArrayList<>());
        WorkflowComponent startComponent = workflowComponentService.getStartComponent();
        WorkflowNode node = new WorkflowNode();
        node.setWorkflowComponentId(startComponent.getId());
        node.setWorkflowId(workflow.getId());
        node.setRemark(userInputTitle);
        node.setUuid(UuidUtil.createShort());
        node.setTitle(startNodeTitle);
        node.setInputConfig(nodeInputConfig);
        baseMapper.insert(node);
        return node;
    }
}
