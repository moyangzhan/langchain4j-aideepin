package com.moyz.adi.common.workflow.node.knowledgeretrieval;

import tools.jackson.databind.node.ObjectNode;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.dto.workflow.WfNodeWarning;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.rag.EmbeddingRag;
import com.moyz.adi.common.rag.EmbeddingRagContext;
import com.moyz.adi.common.service.KbDocumentService;
import com.moyz.adi.common.service.KnowledgeBaseService;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.SpringUtil;
import com.moyz.adi.common.vo.RetrieverCreateParam;
import com.moyz.adi.common.workflow.NodeProcessResult;
import com.moyz.adi.common.workflow.WfNodeState;
import com.moyz.adi.common.workflow.WfState;
import com.moyz.adi.common.workflow.data.NodeIOData;
import com.moyz.adi.common.workflow.node.AbstractWfNode;
import com.moyz.adi.common.workflow.metrics.KnowledgeRetrievalMetrics;
import dev.langchain4j.rag.content.Content;
import dev.langchain4j.rag.content.retriever.ContentRetriever;
import dev.langchain4j.rag.query.Query;
import dev.langchain4j.store.embedding.filter.comparison.IsEqualTo;
import dev.langchain4j.store.embedding.filter.comparison.IsIn;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;

import java.util.HashSet;
import java.util.List;

import static com.moyz.adi.common.cosntant.AdiConstant.MetadataKey.KB_UUID;
import static com.moyz.adi.common.cosntant.AdiConstant.RAG_RETRIEVE_MIN_SCORE_DEFAULT;
import static com.moyz.adi.common.cosntant.AdiConstant.WorkflowConstant.DEFAULT_OUTPUT_PARAM_NAME;
import static com.moyz.adi.common.enums.ErrorEnum.*;
import static com.moyz.adi.common.enums.ErrorEnum.B_BREAK_SEARCH;

/**
 * Knowledge retrieval node. The node config follows KnowledgeRetrievalNodeConfig.
 */
@Slf4j
public class KnowledgeRetrievalNode extends AbstractWfNode {

    public KnowledgeRetrievalNode(WorkflowComponent wfComponent, WorkflowNode nodeDef, WfState wfState, WfNodeState nodeState) {
        super(wfComponent, nodeDef, wfState, nodeState);
        state.setMetrics(new KnowledgeRetrievalMetrics());
    }

    public static String knowledgeBaseUuid(ObjectNode nodeConfig) {
        if (null == nodeConfig || !nodeConfig.hasNonNull("knowledge_base_uuid")) {
            return "";
        }
        return StringUtils.defaultString(nodeConfig.get("knowledge_base_uuid").asText());
    }

    /**
     * Static check run when a workflow is saved:
     * warns when the referenced knowledge base is missing or the saver cannot read it.
     * Never blocks the save.
     *
     * @param user the saver; never null, the caller skips this check without one
     * @return the warning when the knowledge base is not readable, otherwise null
     */
    public static WfNodeWarning checkOnSave(ObjectNode nodeConfig, User user) {
        String kbUuid = knowledgeBaseUuid(nodeConfig);
        if (StringUtils.isBlank(kbUuid)) {
            return null;
        }
        try {
            SpringUtil.getBean(KnowledgeBaseService.class).checkReadPrivilege(user, kbUuid);
            return null;
        } catch (BaseException e) {
            WfNodeWarning warning = new WfNodeWarning();
            warning.setTarget(StringUtils.defaultIfBlank(nodeConfig.path("knowledge_base_name").asText(""), kbUuid));
            warning.setReason(SpringUtil.getMessage(A_WF_KB_NOT_READABLE.getInfo()));
            return warning;
        }
    }

    public static boolean clearKnowledgeBase(ObjectNode nodeConfig) {
        if (StringUtils.isBlank(knowledgeBaseUuid(nodeConfig))) {
            return false;
        }
        nodeConfig.put("knowledge_base_uuid", "");
        nodeConfig.put("knowledge_base_name", "");
        return true;
    }

    /**
     * The node config format, for example:
     * {"knowledge_base_uuid": "","score":0.6,"top_n":3,"is_strict": false, "default_response":"..."}
     * A run without input returns an empty result before anything is read,
     * so read access to the knowledge base is not checked in that case.
     */
    @Override
    public NodeProcessResult onProcess() {
        ObjectNode objectConfig = node.getNodeConfig();
        if (objectConfig.isEmpty()) {
            throw new BaseException(A_WF_NODE_CONFIG_NOT_FOUND);
        }
        KnowledgeRetrievalNodeConfig nodeConfigObj = JsonUtil.fromJson(objectConfig, KnowledgeRetrievalNodeConfig.class);
        if (null == nodeConfigObj || StringUtils.isBlank(nodeConfigObj.getKnowledgeBaseUuid())) {
            log.warn("Knowledge retrieval node configuration not found");
            throw new BaseException(A_WF_NODE_CONFIG_ERROR);
        }
        String kbUuid = nodeConfigObj.getKnowledgeBaseUuid();
        log.info("KnowledgeRetrievalNode config:{}", nodeConfigObj);
        String textInput = getFirstInputText();
        if (StringUtils.isBlank(textInput)) {
            log.warn("Input content is empty");
            return NodeProcessResult
                    .builder()
                    .content(List.of(NodeIOData.createByText(DEFAULT_OUTPUT_PARAM_NAME, "", "")))
                    .build();
        }
        SpringUtil.getBean(KnowledgeBaseService.class).checkReadPrivilege(wfState.getUser(), kbUuid);
        RetrieverCreateParam kbRetrieveParam = RetrieverCreateParam.builder()
                .filter(new IsEqualTo(AdiConstant.MetadataKey.KB_UUID, kbUuid))
                .maxResults(nodeConfigObj.getTopN())
                .minScore(nodeConfigObj.getScore())
                .breakIfSearchMissed(nodeConfigObj.getIsStrict())
                .excludedItemUuids(new HashSet<>(SpringUtil.getBean(KbDocumentService.class).listDisabledItemUuids(kbUuid)))
                .build();
        EmbeddingRag embeddingRag = EmbeddingRagContext.get(AdiConstant.RetrieveContentFrom.KNOWLEDGE_BASE);
        ContentRetriever retriever = embeddingRag.createRetriever(kbRetrieveParam);
        StringBuilder resp = new StringBuilder();
        try {
            List<Content> contents = retriever.retrieve(Query.from(textInput));
            //记录检索指标 | Record retrieval metrics
            ((KnowledgeRetrievalMetrics) state.getMetrics()).setRetrievalCount(contents.size());
            for (Content content : contents) {
                resp.append(content.textSegment().text());
            }
        } catch (BaseException e) {
            if (B_BREAK_SEARCH.getCode().equals(e.getCode())) {
                log.warn("Search interrupted by user");
            } else {
                log.error("KnowledgeRetrievalNode retrieve error", e);
                throw e;
            }
        }
        String respText = resp.toString();
        if (StringUtils.isBlank(respText) && StringUtils.isNotBlank(nodeConfigObj.getDefaultResponse())) {
            respText = nodeConfigObj.getDefaultResponse();
        }
        return NodeProcessResult
                .builder()
                .content(List.of(NodeIOData.createByText(DEFAULT_OUTPUT_PARAM_NAME, "", respText)))
                .build();
    }
}
