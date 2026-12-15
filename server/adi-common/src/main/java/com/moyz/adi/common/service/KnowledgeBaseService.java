package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.baomidou.mybatisplus.spring.service.impl.ServiceImpl;
import com.baomidou.mybatisplus.extension.toolkit.ChainWrappers;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.cosntant.RedisKeyConstant;
import com.moyz.adi.common.dto.KbEditReq;
import com.moyz.adi.common.dto.KbInfoResp;
import com.moyz.adi.common.dto.KbChatDto;
import com.moyz.adi.common.dto.KbSearchReq;
import com.moyz.adi.common.dto.RefGraphDto;
import com.moyz.adi.common.entity.*;
import com.moyz.adi.common.enums.LLMCallRecordSourceType;
import com.moyz.adi.common.enums.SegmentModeEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.file.FileOperatorContext;
import com.moyz.adi.common.helper.LLMContext;
import com.moyz.adi.common.helper.SseManager;
import com.moyz.adi.common.languagemodel.AbstractLLMService;
import com.moyz.adi.common.mapper.KnowledgeBaseMapper;
import com.moyz.adi.common.memory.shortterm.MapDBChatMemoryStore;
import com.moyz.adi.common.rag.*;
import com.moyz.adi.common.util.*;
import com.moyz.adi.common.util.NumberUtil;
import com.moyz.adi.common.vo.*;
import dev.langchain4j.data.document.Document;
import dev.langchain4j.data.message.ChatMessage;
import dev.langchain4j.model.TokenCountEstimator;
import dev.langchain4j.model.chat.ChatModel;
import dev.langchain4j.model.chat.response.ChatResponse;
import dev.langchain4j.rag.content.Content;
import dev.langchain4j.rag.content.retriever.ContentRetriever;
import dev.langchain4j.store.embedding.filter.comparison.IsEqualTo;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.tuple.Pair;
import org.springframework.beans.BeanUtils;
import org.springframework.context.annotation.Lazy;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.http.ResponseEntity;
import org.springframework.scheduling.annotation.Async;
import org.springframework.scheduling.annotation.Scheduled;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;
import org.springframework.web.multipart.MultipartFile;
import org.springframework.web.servlet.mvc.method.annotation.SseEmitter;

import java.text.MessageFormat;
import java.time.Duration;
import java.time.LocalDateTime;
import java.util.*;
import java.util.concurrent.TimeUnit;
import java.util.stream.Collectors;

import static com.moyz.adi.common.cosntant.AdiConstant.RetrieveContentFrom.KNOWLEDGE_BASE;
import static com.moyz.adi.common.cosntant.AdiConstant.SSE_TIMEOUT;
import static com.moyz.adi.common.cosntant.AdiConstant.SysConfigKey.QUOTA_BY_QA_ASK_DAILY;
import static com.moyz.adi.common.cosntant.RedisKeyConstant.KB_STATISTIC_RECALCULATE_SIGNAL;
import static com.moyz.adi.common.cosntant.RedisKeyConstant.USER_INDEXING;
import static com.moyz.adi.common.enums.ErrorEnum.*;
import static com.moyz.adi.common.util.LocalDateTimeUtil.PATTERN_YYYY_MM_DD;

@Slf4j
@Service
public class KnowledgeBaseService extends ServiceImpl<KnowledgeBaseMapper, KnowledgeBase> {

    @Lazy
    @Resource
    private KnowledgeBaseService self;

    @Resource
    private StringRedisTemplate stringRedisTemplate;

    @Resource
    private KbDocumentService kbDocumentService;

    @Resource
    private IndexTaskService indexTaskService;

    @Resource
    private KnowledgeBaseChatService knowledgeBaseChatService;

    @Resource
    private KnowledgeBaseStarService knowledgeBaseStarRecordService;

    @Resource
    private FileService fileService;

    @Resource
    private SseManager sseManager;

    @Resource
    private UserDayCostService userDayCostService;

    @Resource
    private AiModelService aiModelService;

    @Resource
    private DocumentSegmentService documentSegmentService;

    @Resource
    private DocumentQaModeService documentQaModeService;

    @Resource
    private LLMCallRecordService llmCallRecordService;

    public KnowledgeBase saveOrUpdate(KbEditReq kbEditReq) {
        boolean isEdit = null != kbEditReq.getId() && kbEditReq.getId() > 0;
        if (null == kbEditReq.getIngestModelId() || kbEditReq.getIngestModelId() <= 0) {
            // Editing requires an explicit model: silently substituting the first available
            // one would mask caller bugs; only creation keeps the auto default
            if (isEdit) {
                throw new BaseException(A_PARAMS_ERROR);
            }
        }
        KnowledgeBase knowledgeBase = new KnowledgeBase();
        BeanUtils.copyProperties(kbEditReq, knowledgeBase, "id", "uuid", "ingestTokenizer", "ingestEmbeddingModel");
        if (null != kbEditReq.getIngestModelId() && kbEditReq.getIngestModelId() > 0) {
            knowledgeBase.setIngestModelName(aiModelService.getByIdOrThrow(kbEditReq.getIngestModelId()).getName());
        } else {
            // No model specified on creation: default to the first available one
            LLMContext.getFirstEnableAndFree().ifPresent(llmService -> {
                knowledgeBase.setIngestModelName(llmService.getAiModel().getName());
                knowledgeBase.setIngestModelId(llmService.getAiModel().getId());
            });
        }
        if (StringUtils.isNotBlank(kbEditReq.getIngestTokenEstimator()) && AdiConstant.TokenEstimator.ALL.contains(kbEditReq.getIngestTokenEstimator())) {
            knowledgeBase.setIngestTokenEstimator(kbEditReq.getIngestTokenEstimator());
        }
        if (!isEdit) {
            User user = ThreadContext.getCurrentUser();
            knowledgeBase.setUuid(UuidUtil.createShort());
            knowledgeBase.setOwnerId(user.getId());
            knowledgeBase.setOwnerUuid(user.getUuid());
            knowledgeBase.setOwnerName(user.getName());
            baseMapper.insert(knowledgeBase);
        } else {
            checkWritePrivilege(kbEditReq.getId(), null);
            knowledgeBase.setId(kbEditReq.getId());
            baseMapper.updateById(knowledgeBase);
            // 分段参数保存后仅对后续索引生效：不自动重建存量（重建是显式操作，见 rebuild）
        }
        return knowledgeBase;
    }

    /**
     * 库级全量重建：全库文档逐个入队指定维度的索引任务（不改动任何分段内容）。
     * embedding=按现有分段重新向量化（执行侧复用段行，仅无分段的文档按当前分段设置补切；问答文档重嵌其问题）；
     * graphical=图谱重抽（任务自带先清后抽）。
     */
    public boolean rebuild(String kbUuid, String indexType) {
        checkWritePrivilege(null, kbUuid);
        getOrThrow(kbUuid);
        if (!AdiConstant.DOC_INDEX_TYPE_EMBEDDING.equals(indexType) && !AdiConstant.DOC_INDEX_TYPE_GRAPHICAL.equals(indexType)) {
            throw new BaseException(A_PARAMS_ERROR);
        }
        User user = ThreadContext.getCurrentUser();
        LambdaQueryWrapper<KbDocument> wrapper = new LambdaQueryWrapper<>();
        wrapper.eq(KbDocument::getIsDeleted, false);
        wrapper.eq(KbDocument::getKbUuid, kbUuid);
        BizPager.oneByOneWithAnchor(wrapper, kbDocumentService, KbDocument::getId,
                kbItem -> indexTaskService.enqueueDocument(kbUuid, kbItem.getUuid(), indexType, user));
        return true;
    }

    /**
     * 批量导入 QA 对（Dify 格式）：生成 qa 模式文档并触发向量化（含 USER_INDEXING 守卫）
     */
    public KbDocument uploadQa(String kbUuid, MultipartFile file) {
        checkWritePrivilege(null, kbUuid);
        KnowledgeBase knowledgeBase = getOrThrow(kbUuid);
        String fileName = file.getOriginalFilename();
        KbDocument doc = documentQaModeService.importQa(knowledgeBase, fileName == null || fileName.isBlank() ? "qa_import" : fileName, file);
        indexItems(List.of(doc.getUuid()), List.of(AdiConstant.DOC_INDEX_TYPE_EMBEDDING));
        stringRedisTemplate.opsForSet().add(KB_STATISTIC_RECALCULATE_SIGNAL, kbUuid);
        return doc;
    }

    public List<AdiFile> uploadDocs(String kbUuid, Boolean embedding, MultipartFile[] docs, List<String> indexTypes) {
        if (ArrayUtils.isEmpty(docs)) {
            return Collections.emptyList();
        }
        checkWritePrivilege(null, kbUuid);
        List<AdiFile> result = new ArrayList<>();
        KnowledgeBase knowledgeBase = ChainWrappers.lambdaQueryChain(baseMapper)
                .eq(KnowledgeBase::getUuid, kbUuid)
                .eq(KnowledgeBase::getIsDeleted, false)
                .oneOpt()
                .orElseThrow(() -> new BaseException(A_DATA_NOT_FOUND));
        for (MultipartFile doc : docs) {
            try {
                result.add(uploadDoc(knowledgeBase, doc, embedding, indexTypes, SegmentModeEnum.TEXT, null));
            } catch (Exception e) {
                log.warn("uploadDocs fail,fileName:{}", doc.getOriginalFilename(), e);
            }
        }
        return result;
    }

    /**
     * @param segmentMode       segment mode; qa parses the file as Q&A pair data (Dify-format xlsx/csv),
     *                          one Q&A document per file
     * @param childMaxChunkSize child chunk max token size, used by parent-child mode only
     */
    public AdiFile uploadDoc(String kbUuid, Boolean indexAfterUpload, MultipartFile doc, List<String> indexTypes,
                             SegmentModeEnum segmentMode, Integer childMaxChunkSize) {
        checkWritePrivilege(null, kbUuid);
        KnowledgeBase knowledgeBase = ChainWrappers.lambdaQueryChain(baseMapper)
                .eq(KnowledgeBase::getUuid, kbUuid)
                .eq(KnowledgeBase::getIsDeleted, false)
                .oneOpt()
                .orElseThrow(() -> new BaseException(A_DATA_NOT_FOUND));
        return uploadDoc(knowledgeBase, doc, indexAfterUpload, indexTypes, segmentMode, childMaxChunkSize);
    }

    private AdiFile uploadDoc(KnowledgeBase knowledgeBase, MultipartFile doc, Boolean indexAfterUpload, List<String> indexTypes,
                              SegmentModeEnum segmentMode, Integer childMaxChunkSize) {
        try {
            String fileName = doc.getOriginalFilename();
            if (SegmentModeEnum.QA == segmentMode) {
                String qaName = fileName == null || fileName.isBlank() ? "qa_import" : fileName;
                if (isQaPairTable(qaName)) {
                    KbDocument qaDoc = documentQaModeService.importQa(knowledgeBase, qaName, doc);
                    String userIndexKey = MessageFormat.format(USER_INDEXING, knowledgeBase.getOwnerId());
                    stringRedisTemplate.opsForValue().setIfAbsent(userIndexKey, "0", 10, TimeUnit.MINUTES);
                    stringRedisTemplate.opsForValue().increment(userIndexKey);
                    try {
                        documentQaModeService.vectorizePendingQaDoc(knowledgeBase, qaDoc, ThreadContext.getCurrentUser());
                    } finally {
                        Long remaining = stringRedisTemplate.opsForValue().decrement(userIndexKey);
                        if (remaining != null && remaining <= 0) {
                            stringRedisTemplate.delete(userIndexKey);
                        }
                    }
                    stringRedisTemplate.opsForSet().add(KB_STATISTIC_RECALCULATE_SIGNAL, knowledgeBase.getUuid());
                    return null;
                }
                AdiFile adiFile = fileService.saveFile(doc, false);
                Document document = FileOperatorContext.loadDocument(adiFile);
                if (null == document) {
                    throw new BaseException(A_FILE_TYPE_NOT_SUPPORTED, qaName);
                }
                String content = document.text().replace("\u0000", "");
                if (StringUtils.isBlank(content)) {
                    throw new BaseException(A_FILE_NO_CONTENT, qaName);
                }
                KbDocument qaDoc = new KbDocument();
                qaDoc.setUuid(UuidUtil.createShort());
                qaDoc.setKbId(knowledgeBase.getId());
                qaDoc.setKbUuid(knowledgeBase.getUuid());
                qaDoc.setSourceFileId(adiFile.getId());
                qaDoc.setTitle(qaName);
                qaDoc.setBrief(StringUtils.substring(content, 0, 200));
                qaDoc.setRemark(content);
                qaDoc.setSegmentMode(SegmentModeEnum.QA);
                kbDocumentService.save(qaDoc);
                fileService.attachRef(adiFile.getUuid());
                stringRedisTemplate.opsForSet().add(KB_STATISTIC_RECALCULATE_SIGNAL, knowledgeBase.getUuid());
                documentQaModeService.autoGenerateQa(ThreadContext.getCurrentUser(), qaDoc);
                return null;
            }
            AdiFile adiFile = fileService.saveFile(doc, false);

            //解析文档
            Document document = FileOperatorContext.loadDocument(adiFile);
            if (null == document) {
                log.warn("This file type:{} cannot be parsed, ignored", adiFile.getExt());
                return adiFile;
            }
//Create knowledge base item
            //创建知识库条目
            String uuid = UuidUtil.createShort();
//PostgreSQL does not support \u0000
            //postgresql不支持\u0000
            String content = document.text().replace("\u0000", "");
            KbDocument knowledgeBaseItem = new KbDocument();
            knowledgeBaseItem.setUuid(uuid);
            knowledgeBaseItem.setKbId(knowledgeBase.getId());
            knowledgeBaseItem.setKbUuid(knowledgeBase.getUuid());
            knowledgeBaseItem.setSourceFileId(adiFile.getId());
            knowledgeBaseItem.setTitle(fileName);
            knowledgeBaseItem.setBrief(StringUtils.substring(content, 0, 200));
            knowledgeBaseItem.setRemark(content);
            // Segment mode is document-level, chosen by the upload entry; defaults to text
            knowledgeBaseItem.setSegmentMode(null == segmentMode ? SegmentModeEnum.TEXT : segmentMode);
            if (null != childMaxChunkSize) {
                if (childMaxChunkSize < AdiConstant.ChildChunkSize.MIN || childMaxChunkSize > AdiConstant.ChildChunkSize.MAX) {
                    throw new BaseException(A_PARAMS_ERROR);
                }
                knowledgeBaseItem.setChildMaxChunkSize(childMaxChunkSize);
            }
            boolean success = kbDocumentService.save(knowledgeBaseItem);
            if (success) {
                fileService.attachRef(adiFile.getUuid());
            }
            if (success && Boolean.TRUE.equals(indexAfterUpload)) {
                // default index type is embedding; empty types would enqueue nothing
                List<String> types = indexTypes.isEmpty() ? List.of(AdiConstant.DOC_INDEX_TYPE_EMBEDDING) : indexTypes;
                kbDocumentService.checkAndIndexing(knowledgeBase, List.of(uuid), types);
            }

            //Replace file path with url
            adiFile.setPath(FileOperatorContext.getFileUrl(adiFile));
            return adiFile;
        } catch (BaseException e) {
            // BaseException carries a user-readable message; rethrow as-is
            throw e;
        } catch (Exception e) {
            log.error("upload error", e);
            throw new BaseException(A_UPLOAD_FAIL);
        }
    }

    /**
     * Q&A upload routing: a spreadsheet carries ready-made pairs and is imported as-is;
     * every other file is treated as a source document for LLM pair generation
     */
    private boolean isQaPairTable(String fileName) {
        String lower = fileName.toLowerCase();
        return lower.endsWith(".xlsx") || lower.endsWith(".xls") || lower.endsWith(".csv");
    }

    /**
     * 索引（向量化、图谱化）
     *
     * @param kbUuid     知识库uuid
     * @param indexTypes 索引类型，如embedding,graphical
     * @return 成功或失败
     */
    public boolean indexing(String kbUuid, List<String> indexTypes) {
        checkWritePrivilege(null, kbUuid);
        KnowledgeBase knowledgeBase = this.getOrThrow(kbUuid);
        LambdaQueryWrapper<KbDocument> wrapper = new LambdaQueryWrapper<>();
        wrapper.eq(KbDocument::getIsDeleted, false);
        // 按知识库uuid过滤该库下所有文档（原误用文档uuid列匹配kbUuid，导致全库索引恒为空）
        wrapper.eq(KbDocument::getKbUuid, kbUuid);
        // 整库重索引=fan-out 每文档一行任务（与任务队列粒度一致，可并行、独立失败隔离）
        User user = ThreadContext.getCurrentUser();
        BizPager.oneByOneWithAnchor(wrapper, kbDocumentService, KbDocument::getId,
                kbItem -> {
                    for (String indexType : indexTypes) {
                        indexTaskService.enqueueDocument(knowledgeBase.getUuid(), kbItem.getUuid(), indexType, user);
                    }
                });
        return true;
    }

    /**
     * 索引知识点（同一知识库下）
     *
     * @param itemUuids  知识点uuid列表
     * @param indexTypes 索引类型，如embedding,graphical
     * @return 成功或失败
     */
    public boolean indexItems(List<String> itemUuids, List<String> indexTypes) {
        if (CollectionUtils.isEmpty(itemUuids)) {
            return false;
        }
        KnowledgeBase knowledgeBase = baseMapper.getByItemUuid(itemUuids.get(0));
        if (knowledgeBase == null) {
            throw new BaseException(A_DATA_NOT_FOUND);
        }
        checkWritePrivilege(null, knowledgeBase.getUuid());
        String userIndexKey = MessageFormat.format(USER_INDEXING, knowledgeBase.getOwnerId());
        Boolean exist = stringRedisTemplate.hasKey(userIndexKey);
        if (Boolean.TRUE.equals(exist)) {
            log.warn("Document is being indexed, please avoid frequent operations, userId:{}", knowledgeBase.getOwnerId());
            throw new BaseException(A_DOC_INDEX_DOING);
        }
        try {
            return kbDocumentService.checkAndIndexing(knowledgeBase, itemUuids, indexTypes);
        } catch (Exception e) {
            log.error("indexItems error", e);
            throw e;
        }
    }

    /**
     * 检查当前用户下的索引任务是否已经结束
     *
     * @return 成功或失败
     */
    public boolean checkIndexIsFinish() {
        String userIndexKey = MessageFormat.format(USER_INDEXING, ThreadContext.getCurrentUserId());
        return Boolean.FALSE.equals(stringRedisTemplate.hasKey(userIndexKey));
    }

    public Page<KbInfoResp> searchMine(String keyword, Boolean includeOthersPublic, Integer currentPage, Integer pageSize) {
        Page<KbInfoResp> result = new Page<>();
        User user = ThreadContext.getCurrentUser();
        Page<KnowledgeBase> knowledgeBasePage;
        if (Boolean.TRUE.equals(user.getIsAdmin())) {
            knowledgeBasePage = baseMapper.searchByAdmin(new Page<>(currentPage, pageSize), keyword);
        } else {
            knowledgeBasePage = baseMapper.searchByUser(new Page<>(currentPage, pageSize), user.getId(), keyword, includeOthersPublic);
        }
        return MPPageUtil.convertToPage(knowledgeBasePage, result, KbInfoResp.class, null);
    }

    public Page<KbInfoResp> search(KbSearchReq req, Integer currentPage, Integer pageSize) {
        Page<KbInfoResp> result = new Page<>();
        LambdaQueryWrapper<KnowledgeBase> wrapper = new LambdaQueryWrapper<>();
        if (StringUtils.isNotBlank(req.getTitle())) {
            wrapper.like(KnowledgeBase::getTitle, req.getTitle());
        }
        if (StringUtils.isNotBlank(req.getOwnerName())) {
            wrapper.like(KnowledgeBase::getOwnerName, req.getOwnerName());
        }
        if (null != req.getIsPublic()) {
            wrapper.eq(KnowledgeBase::getIsPublic, req.getIsPublic());
        }
        if (null != req.getMinItemCount()) {
            wrapper.ge(KnowledgeBase::getItemCount, req.getMinItemCount());
        }
        if (null != req.getMinEmbeddingCount()) {
            wrapper.ge(KnowledgeBase::getEmbeddingCount, req.getMinEmbeddingCount());
        }
        if (null != req.getCreateTime() && req.getCreateTime().length == 2) {
            wrapper.between(KnowledgeBase::getCreateTime, LocalDateTimeUtil.parse(req.getCreateTime()[0]), LocalDateTimeUtil.parse(req.getCreateTime()[1]));
        }
        if (null != req.getUpdateTime() && req.getUpdateTime().length == 2) {
            wrapper.between(KnowledgeBase::getUpdateTime, LocalDateTimeUtil.parse(req.getUpdateTime()[0]), LocalDateTimeUtil.parse(req.getUpdateTime()[1]));
        }
        wrapper.eq(KnowledgeBase::getIsDeleted, false);
        wrapper.orderByDesc(KnowledgeBase::getStarCount, KnowledgeBase::getUpdateTime);
        Page<KnowledgeBase> knowledgeBasePage = baseMapper.selectPage(new Page<>(currentPage, pageSize), wrapper);
        return MPPageUtil.convertToPage(knowledgeBasePage, result, KbInfoResp.class, null);
    }

    public List<KbInfoResp> listByIds(List<Long> ids) {
        if (CollectionUtils.isEmpty(ids)) {
            return Collections.emptyList();
        }
        List<KnowledgeBase> knowledgeBases = baseMapper.selectByIds(ids);
        return MPPageUtil.convertToList(knowledgeBases, KbInfoResp.class);
    }

    public boolean softDelete(String uuid) {
        checkWritePrivilege(null, uuid);
        return ChainWrappers.lambdaUpdateChain(baseMapper)
                .eq(KnowledgeBase::getUuid, uuid)
                .set(KnowledgeBase::getIsDeleted, true)
                .update();
    }

    public SseEmitter sseChat(String chatRecordUuid) {
        getReadableChatOrThrow(chatRecordUuid);
        checkRequestTimesOrThrow();
        String sseUuid = UuidUtil.createShort();
        SseEmitter sseEmitter = new SseEmitter(SSE_TIMEOUT);
        User user = ThreadContext.getCurrentUser();
        if (!sseManager.checkOrComplete(user, sseUuid, sseEmitter)) {
            return sseEmitter;
        }
        sseManager.startSse(user, sseUuid, sseEmitter, null);
        self.retrieveAndPushToLLM(user, sseUuid, chatRecordUuid);
        return sseEmitter;
    }

    /**
     * Blocking knowledge base Q&A: retrieve from knowledge base, then call LLM synchronously.
     *
     * @param user          current user
     * @param knowledgeBase knowledge base entity
     * @param chatDto         QA record DTO
     * @return JSON response with answer
     */
    public Map<String, Object> blockingAsk(User user, KnowledgeBase knowledgeBase, KbChatDto chatDto) {
        TokenEstimatorThreadLocal.setTokenEstimator(knowledgeBase.getIngestTokenEstimator());
        try {
            return doBlockingAsk(user, knowledgeBase, chatDto);
        } finally {
            TokenEstimatorThreadLocal.clearTokenEstimator();
        }
    }

    private Map<String, Object> doBlockingAsk(User user, KnowledgeBase knowledgeBase, KbChatDto chatDto) {
        checkRequestTimesOrThrow();
        KnowledgeBaseMessage chatRecord = knowledgeBaseChatService.getOrThrow(chatDto.getUuid());
        AiModel aiModel = chatRecord.getAiModelId() > 0
                ? aiModelService.getByIdOrThrow(chatRecord.getAiModelId())
                : LLMContext.getAiModel(null, null);

        int maxInputTokens = aiModel.getMaxInputTokens();
        int maxResults = knowledgeBase.getRetrieveMaxResults();
        if (maxResults < 1) {
            String memoryId = knowledgeBase.getUuid() + "_" + user.getUuid();
            int reservedTokens = computeReservedTokens(memoryId, knowledgeBase.getQuerySystemMessage());
            maxResults = EmbeddingRag.getRetrieveMaxResults(chatRecord.getQuestion(), maxInputTokens, reservedTokens);
        }

        // Retrieve from knowledge base
        String knowledgeContext = "";
        if (maxResults == 0) {
            // User question too long, no retrieval possible
            if (Boolean.TRUE.equals(knowledgeBase.getIsStrict())) {
                throw new BaseException(A_PARAMS_ERROR);
            }
        }
        if (maxResults > 0) {
            ChatModel chatModel = LLMContext.getServiceById(knowledgeBase.getIngestModelId(), true).buildChatLLM(
                    ChatModelBuilderProperties.builder()
                            .temperature(knowledgeBase.getQueryLlmTemperature())
                            .build());
            RetrieverCreateParam createParam = RetrieverCreateParam.builder()
                    .chatModel(chatModel)
                    .filter(new IsEqualTo(AdiConstant.MetadataKey.KB_UUID, chatRecord.getKbUuid()))
                    .maxResults(maxResults)
                    .minScore(knowledgeBase.getRetrieveMinScore())
                    .breakIfSearchMissed(knowledgeBase.getIsStrict())
                    .excludedItemUuids(new HashSet<>(kbDocumentService.listDisabledItemUuids(chatRecord.getKbUuid())))
                    .build();
            CompositeRag compositeRag = new CompositeRag(AdiConstant.RetrieveContentFrom.KNOWLEDGE_BASE);
            List<RetrieverWrapper> retrieverWrappers = compositeRag.createRetriever(createParam);

            StringBuilder sb = new StringBuilder();
            for (RetrieverWrapper wrapper : retrieverWrappers) {
                for (Content content : wrapper.getResponse()) {
                    sb.append(content.textSegment().text()).append("\n");
                }
            }
            knowledgeContext = sb.toString();
        }

        // Build prompt
        String prompt = PromptUtil.createPrompt(chatRecord.getQuestion(), "", knowledgeContext, "");

        // Call LLM in blocking mode
        String uuid = UuidUtil.createShort();
        AbstractLLMService llmService = aiModel != null
                ? LLMContext.getServiceOrDefault(null, aiModel.getName())
                : LLMContext.getServiceOrDefault(null, null);
        ChatModelBuilderProperties modelProperties = ChatModelBuilderProperties.builder()
                .temperature(knowledgeBase.getQueryLlmTemperature())
                .build();
        ChatModelRequest chatRequestParams = ChatModelRequest.builder()
                .memoryId(knowledgeBase.getUuid() + "_" + user.getUuid())
                .systemMessage(knowledgeBase.getQuerySystemMessage())
                .userMessage(prompt)
                .build();
        SseAskParam sseAskParam = SseAskParam.builder()
                .user(user)
                .uuid(uuid)
                .modelProperties(modelProperties)
                .httpRequestParams(chatRequestParams)
                .build();

        long llmStartTime = System.currentTimeMillis();
        ChatResponse chatResponse = llmService.chat(sseAskParam);
        int llmDuration = NumberUtil.saturatedCastToInt(System.currentTimeMillis() - llmStartTime);

        // Update QA record
        KnowledgeBaseMessage updateRecord = new KnowledgeBaseMessage();
        updateRecord.setId(chatRecord.getId());
        updateRecord.setPrompt(prompt);
        updateRecord.setAnswer(chatResponse.aiMessage().text());
        knowledgeBaseChatService.updateById(updateRecord);

        // Aggregate token usage across all LLM calls in this request (a single chat() may
        // recurse through multiple tool calls, each cached under the same uuid in Redis).
        Pair<Integer, Integer> tokenCost = LLMTokenUtil.calAllTokenCostByUuid(stringRedisTemplate, uuid);
        int totalInputTokens = tokenCost.getLeft();
        int totalOutputTokens = tokenCost.getRight();
        int allToken = totalInputTokens + totalOutputTokens;

        // Record token consumption and save LLM call record
        if (allToken > 0) {
            userDayCostService.appendCostToUser(user, allToken, false);
            LLMCallRecord callRecord = new LLMCallRecord();
            callRecord.setUuid(UuidUtil.createShort());
            callRecord.setSourceType(LLMCallRecordSourceType.KNOWLEDGE_BASE_QA.getValue());
            callRecord.setSourceId(chatRecord.getId());
            callRecord.setUserId(user.getId());
            callRecord.setModelPlatform(aiModel.getPlatform());
            callRecord.setModelName(aiModel.getName());
            callRecord.setInputTokens(totalInputTokens);
            callRecord.setOutputTokens(totalOutputTokens);
            callRecord.setDuration(llmDuration);
            llmCallRecordService.saveAsync(callRecord);
        }

        // Build response
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("message_id", uuid);
        data.put("answer", chatResponse.aiMessage().text());
        if (allToken > 0) {
            Map<String, Object> usage = new LinkedHashMap<>();
            usage.put("prompt_tokens", totalInputTokens);
            usage.put("completion_tokens", totalOutputTokens);
            usage.put("total_tokens", allToken);
            data.put("usage", usage);
        }
        return data;
    }

    /**
     * Star or unstar
     *
     * @param user   用户
     * @param kbUuid 知识库uuid
     * @return true:star;false:unstar
     */
    @Transactional
    public boolean toggleStar(User user, String kbUuid) {

        KnowledgeBase knowledgeBase = self.getOrThrow(kbUuid);
        // starring requires a readable KB (owner or public): without the check a private KB's
        // existence can be probed and its star count inflated by strangers
        if (!Boolean.TRUE.equals(user.getIsAdmin())
                && !knowledgeBase.getOwnerId().equals(user.getId())
                && !Boolean.TRUE.equals(knowledgeBase.getIsPublic())) {
            // NOT_FOUND (same as checkReadPrivilege): an auth error would disclose that the
            // private KB exists
            throw new BaseException(A_DATA_NOT_FOUND);
        }
        boolean star;
        KnowledgeBaseStar oldRecord = knowledgeBaseStarRecordService.getRecord(user.getId(), kbUuid);
        if (null == oldRecord) {
            KnowledgeBaseStar starRecord = new KnowledgeBaseStar();
            starRecord.setUserId(user.getId());
            starRecord.setUserUuid(user.getUuid());
            starRecord.setKbId(knowledgeBase.getId());
            starRecord.setKbUuid(kbUuid);
            knowledgeBaseStarRecordService.save(starRecord);

            star = true;
        } else {
            //Deleted means unstar
            knowledgeBaseStarRecordService.lambdaUpdate()
                    .eq(KnowledgeBaseStar::getId, oldRecord.getId())
                    .set(KnowledgeBaseStar::getIsDeleted, !oldRecord.getIsDeleted())
                    .update();
            star = oldRecord.getIsDeleted();
        }
        int starCount = star ? knowledgeBase.getStarCount() + 1 : knowledgeBase.getStarCount() - 1;
        ChainWrappers.lambdaUpdateChain(baseMapper)
                .eq(KnowledgeBase::getId, knowledgeBase.getId())
                .set(KnowledgeBase::getStarCount, starCount)
                .update();
        return star;
    }

    /**
     * 知识库问答限额判断
     */
    private void checkRequestTimesOrThrow() {
        String key = MessageFormat.format(RedisKeyConstant.AQ_ASK_TIMES, ThreadContext.getCurrentUserId(), LocalDateTimeUtil.format(LocalDateTime.now(), PATTERN_YYYY_MM_DD));
        String askTimes = stringRedisTemplate.opsForValue().get(key);
        String askQuota = SysConfigService.getByKey(QUOTA_BY_QA_ASK_DAILY);
        if (null != askQuota && null != askTimes && Integer.parseInt(askTimes) >= Integer.parseInt(askQuota)) {
            throw new BaseException(A_QA_ASK_LIMIT);
        }
        stringRedisTemplate.opsForValue().increment(key);
        stringRedisTemplate.expire(key, Duration.ofDays(1));
    }

    /**
     * 文档召回并将请求发送给LLM
     *
     * @param user         当前提问的用户
     * @param sseUuid      SSE 请求标识 / SSE request identifier
     * @param chatRecordUuid 知识库uuid
     */
    @Async
    public void retrieveAndPushToLLM(User user, String sseUuid, String chatRecordUuid) {
        log.info("retrieveAndPushToLLM,chatRecordUuid:{},userId:{}", chatRecordUuid, user.getId());
        KnowledgeBaseMessage chatRecord = knowledgeBaseChatService.getOrThrow(chatRecordUuid);
        KnowledgeBase knowledgeBase = getOrThrow(chatRecord.getKbUuid());
        AiModel aiModel = aiModelService.getByIdOrThrow(chatRecord.getAiModelId());

        TokenEstimatorThreadLocal.setTokenEstimator(knowledgeBase.getIngestTokenEstimator());

        try {
            int maxInputTokens = aiModel.getMaxInputTokens();
            int maxResults = knowledgeBase.getRetrieveMaxResults();
//maxResults < 1 means the system auto-calculates based on model maxInputTokens
            //maxResults < 1 表示由系统根据设置的模型maxInputTokens自动计算大小
            if (maxResults < 1) {
                String memoryId = chatRecord.getKbUuid() + "_" + user.getUuid();
                int reservedTokens = computeReservedTokens(memoryId, knowledgeBase.getQuerySystemMessage());
                maxResults = EmbeddingRag.getRetrieveMaxResults(chatRecord.getQuestion(), maxInputTokens, reservedTokens);
            }

            SseAskParam sseAskParam = new SseAskParam();
            sseAskParam.setUuid(chatRecord.getUuid());
            sseAskParam.setHttpRequestParams(
                    ChatModelRequest.builder()
                            .memoryId(chatRecord.getKbUuid() + "_" + user.getUuid())
                            .systemMessage(knowledgeBase.getQuerySystemMessage())
                            .userMessage(chatRecord.getQuestion())
                            .build()
            );
            sseAskParam.setModelProperties(
                    ChatModelBuilderProperties.builder()
                            .temperature(knowledgeBase.getQueryLlmTemperature())
                            .build()
            );
            sseAskParam.setSseUuid(sseUuid);
            sseAskParam.setModelName(aiModel.getName());
            // consumed by the QA LLM call record (model_platform column); was never set before
            sseAskParam.setModelPlatform(aiModel.getPlatform());
            sseAskParam.setUser(user);
            if (maxResults == 0) {
                log.info("User question too long, no need to retrieve docs; strict mode returns error, relaxed mode continues to LLM");
                if (Boolean.TRUE.equals(knowledgeBase.getIsStrict())) {
                    sseManager.sendErrorAndComplete(user.getId(), sseUuid, "Question too long, max " + maxInputTokens + " tokens");
                } else {
                    long llmStartTime = System.currentTimeMillis();
                    sseManager.call(sseAskParam, (response, questionMeta, answerMeta) -> {
                                answerMeta.setDuration(NumberUtil.saturatedCastToInt(System.currentTimeMillis() - llmStartTime));
                                sseManager.sendComplete(user.getId(), sseUuid, questionMeta, answerMeta, null);
                                updateChatRecord(
                                        UpdateMessageParam.builder()
                                                .user(user)
                                                .chatRecord(chatRecord)
                                                .retrievers(null)
                                                .sseAskParam(sseAskParam)
                                                .response(response.getContent())
                                                .duration(answerMeta.getDuration())
                                                .isTokenFree(aiModel.getIsFree())
                                                .build());
                            }
                    );
                }
            } else {
                log.info("Performing RAG request, maxResults:{}", maxResults);
                ChatModel chatModel = LLMContext.getServiceById(knowledgeBase.getIngestModelId(), true).buildChatLLM(
                        ChatModelBuilderProperties.builder()
                                .temperature(knowledgeBase.getQueryLlmTemperature())
                                .build());
                RetrieverCreateParam createParam = RetrieverCreateParam.builder()
                        .chatModel(chatModel)
                        .filter(new IsEqualTo(AdiConstant.MetadataKey.KB_UUID, chatRecord.getKbUuid()))
                        .maxResults(maxResults)
                        .minScore(knowledgeBase.getRetrieveMinScore())
                        .breakIfSearchMissed(knowledgeBase.getIsStrict())
                        .excludedItemUuids(new HashSet<>(kbDocumentService.listDisabledItemUuids(chatRecord.getKbUuid())))
                        .build();
                CompositeRag compositeRag = new CompositeRag(KNOWLEDGE_BASE);
                List<RetrieverWrapper> retrieverWrappers = compositeRag.createRetriever(createParam);
                List<ContentRetriever> retrievers = retrieverWrappers.stream().map(RetrieverWrapper::getRetriever).toList();
                long llmStartTime = System.currentTimeMillis();
                compositeRag.ragChat(retrievers, sseAskParam, (response, promptMeta, answerMeta) -> {
                            answerMeta.setDuration(NumberUtil.saturatedCastToInt(System.currentTimeMillis() - llmStartTime));
                            sseManager.sendComplete(user.getId(), sseAskParam.getSseUuid(), promptMeta, answerMeta, null);
                            updateChatRecord(
                                    UpdateMessageParam.builder()
                                            .user(user)
                                            .chatRecord(chatRecord)
                                            .retrievers(retrievers)
                                            .sseAskParam(sseAskParam)
                                            .response(response)
                                            .duration(answerMeta.getDuration())
                                            .isTokenFree(aiModel.getIsFree())
                                            .build());
                        }
                );
            }
        } finally {
            TokenEstimatorThreadLocal.clearTokenEstimator();
        }
    }

    /**
     * Calculates the number of tokens to reserve from the retrieval budget (chat history + system message).
     * <p>The tokenizer is taken from {@link TokenEstimatorThreadLocal} so it stays consistent with the one used
     * elsewhere in the same request. Reading short-term memory is best-effort: on failure it is treated as 0
     * and does not affect the main flow.</p>
     */
    private static int computeReservedTokens(String memoryId, String systemMessage) {
        TokenCountEstimator tokenizer = TokenEstimatorFactory.create(TokenEstimatorThreadLocal.getTokenEstimator());
        int tokens = 0;
        try {
            List<ChatMessage> messages = MapDBChatMemoryStore.getSingleton().getMessages(memoryId);
            if (messages != null && !messages.isEmpty()) {
                tokens += tokenizer.estimateTokenCountInMessages(messages);
            }
        } catch (Exception e) {
            log.warn("Failed to load chat memory for token estimation, memoryId:{}", memoryId, e);
        }
        if (StringUtils.isNotBlank(systemMessage)) {
            tokens += tokenizer.estimateTokenCountInText(systemMessage);
        }
        return tokens;
    }

    private void updateChatRecord(UpdateMessageParam updateChatParam) {

        Pair<Integer, Integer> inputOutputTokenCost = LLMTokenUtil.calAllTokenCostByUuid(stringRedisTemplate, updateChatParam.getSseAskParam().getUuid());

        KnowledgeBaseMessage chatRecord = updateChatParam.getChatRecord();
        User user = updateChatParam.getUser();

        KnowledgeBaseMessage updateRecord = new KnowledgeBaseMessage();
        updateRecord.setId(chatRecord.getId());
        updateRecord.setPrompt(updateChatParam.getSseAskParam().getHttpRequestParams().getUserMessage());
        updateRecord.setAnswer(updateChatParam.getResponse());
        knowledgeBaseChatService.updateById(updateRecord);

        //Save LLM call record
        LLMCallRecord callRecord = new LLMCallRecord();
        callRecord.setUuid(UuidUtil.createShort());
        callRecord.setSourceType(LLMCallRecordSourceType.KNOWLEDGE_BASE_QA.getValue());
        callRecord.setSourceId(chatRecord.getId());
        callRecord.setUserId(user.getId());
        callRecord.setModelPlatform(updateChatParam.getSseAskParam().getModelPlatform());
        callRecord.setModelName(updateChatParam.getSseAskParam().getModelName());
        callRecord.setInputTokens(inputOutputTokenCost.getLeft());
        callRecord.setOutputTokens(inputOutputTokenCost.getRight());
        callRecord.setDuration(updateChatParam.getDuration());
        llmCallRecordService.saveAsync(callRecord);

        createRef(updateChatParam.getRetrievers(), user, chatRecord.getId());
        //用户本次请求消耗的token数指的是整个RAG过程中消耗的token数量，其中可能涉及到多次LLM请求
        int allToken = inputOutputTokenCost.getLeft() + inputOutputTokenCost.getRight();
        log.info("User {} total token consumption for this request: {}", user.getName(), allToken);
        if (allToken > 0) {
            userDayCostService.appendCostToUser(user, allToken, updateChatParam.isTokenFree());
        }
    }

    /**
     * 创建引用记录
     *
     * @param retrievers 召回器
     * @param user       用户
     * @param chatId       问答id
     */
    private void createRef(List<ContentRetriever> retrievers, User user, Long chatId) {
        if (CollectionUtils.isEmpty(retrievers)) {
            return;
        }
        Set<String> embeddingHitItemUuids = new HashSet<>();
        Set<String> graphHitItemUuids = new HashSet<>();
        for (ContentRetriever retriever : retrievers) {
            if (retriever instanceof AdiEmbeddingStoreContentRetriever embeddingRetriever) {
                Map<String, Double> embeddingToScore = embeddingRetriever.getRetrievedEmbeddingToScore();
                knowledgeBaseChatService.createEmbeddingRefs(user, chatId, embeddingToScore);
                // Increment segment-level hit count (text segment / question / child chunk, with propagation to answers/parents)
                List<String> embeddingIds = new ArrayList<>(embeddingToScore.keySet());
                documentSegmentService.incrementHitCounts(embeddingIds);
                // Collect document UUIDs for document-level embedding hit count (from the relational segment tables)
                embeddingHitItemUuids.addAll(documentSegmentService.selectDocUuidsByEmbeddingIds(embeddingIds));
            } else if (retriever instanceof GraphStoreContentRetriever graphRetriever) {
                RefGraphDto graphDto = graphRetriever.getGraphRef();
                knowledgeBaseChatService.createGraphRefs(user, chatId, graphDto);
                // Collect document UUIDs from graph vertices metadata (may be comma-separated)
                if (graphDto.getVertices() != null) {
                    for (GraphVertex vertex : graphDto.getVertices()) {
                        if (vertex.getMetadata() != null) {
                            Object raw = vertex.getMetadata().get(AdiConstant.MetadataKey.KB_ITEM_UUID);
                            if (raw != null && StringUtils.isNotBlank(String.valueOf(raw)) && !"null".equals(String.valueOf(raw))) {
                                graphHitItemUuids.addAll(Arrays.stream(String.valueOf(raw).split(","))
                                        .map(String::trim)
                                        .filter(StringUtils::isNotBlank)
                                        .collect(Collectors.toSet()));
                            }
                        }
                    }
                }
            }
        }
        // Increment document-level hit counts (embedding and graph tracked independently)
        if (!embeddingHitItemUuids.isEmpty()) {
            kbDocumentService.incrementEmbeddingHitCount(new ArrayList<>(embeddingHitItemUuids));
        }
        if (!graphHitItemUuids.isEmpty()) {
            kbDocumentService.incrementGraphHitCount(new ArrayList<>(graphHitItemUuids));
        }
    }

    public KnowledgeBase getOrThrow(String kbUuid) {
        return ChainWrappers.lambdaQueryChain(baseMapper)
                .eq(KnowledgeBase::getUuid, kbUuid)
                .eq(KnowledgeBase::getIsDeleted, false)
                .oneOpt().orElseThrow(() -> new BaseException(A_DATA_NOT_FOUND));
    }

    /**
     * Resolve a knowledge base only after checking whether the current user may read it.
     * Keeping the lookup and authorization together prevents callers from accidentally
     * resolving a private knowledge base before applying the read check.
     */
    public KnowledgeBase getReadableOrThrow(String kbUuid) {
        KnowledgeBase knowledgeBase = getOrThrow(kbUuid);
        ensureReadPrivilege(knowledgeBase, ThreadContext.getCurrentUser());
        return knowledgeBase;
    }

    /**
     * Resolve a QA record and authorize access through its owning knowledge base.
     * QA UUIDs are otherwise sufficient to reach private document references and answers.
     */
    public KnowledgeBaseMessage getReadableChatOrThrow(String chatRecordUuid) {
        KnowledgeBaseMessage chatRecord = knowledgeBaseChatService.getOrThrow(chatRecordUuid);
        getReadableOrThrow(chatRecord.getKbUuid());
        return chatRecord;
    }

    /**
     * Read authorization for a knowledge base's content: allow the owner, an admin,
     * or anyone when the knowledge base is public. This mirrors the (owner-only)
     * write-side checkWritePrivilege so that the read endpoints are scoped too. Denials
     * are reported as A_DATA_NOT_FOUND to avoid leaking the existence of other
     * users' private knowledge bases.
     * Only for request threads: the user comes from {@link ThreadContext}, so on a thread without
     * a request this checks as an anonymous caller.
     */
    public void checkReadPrivilege(String kbUuid) {
        ensureReadPrivilege(getOrThrow(kbUuid), ThreadContext.getCurrentUser());
    }

    /**
     * Same read check as {@link #checkReadPrivilege(String)},
     * for the given user instead of the current thread's user. Accepts a null user,
     * which is checked as an anonymous caller.
     */
    public void checkReadPrivilege(User user, String kbUuid) {
        ensureReadPrivilege(getOrThrow(kbUuid), user);
    }

    private void ensureReadPrivilege(KnowledgeBase kb, User user) {
        if (Boolean.TRUE.equals(kb.getIsPublic())) {
            return;
        }
        if (null != user && (Boolean.TRUE.equals(user.getIsAdmin()) || user.getId().equals(kb.getOwnerId()))) {
            return;
        }
        throw new BaseException(A_DATA_NOT_FOUND);
    }

    /**
     * Set update knowledge base stat signal
     *
     * @param kbUuid 知识库uuid
     */
    public void updateStatistic(String kbUuid) {
        stringRedisTemplate.opsForSet().add(KB_STATISTIC_RECALCULATE_SIGNAL, kbUuid);
    }

    public int countTodayCreated() {
        LocalDateTime now = LocalDateTime.now();
        LocalDateTime beginTime = LocalDateTime.of(now.getYear(), now.getMonth(), now.getDayOfMonth(), 0, 0, 0);
        LocalDateTime endTime = beginTime.plusDays(1);
        return baseMapper.countCreatedByTimePeriod(beginTime, endTime);
    }

    public int countAllCreated() {
        return baseMapper.countAllCreated();
    }

    /**
     * Update knowledge base stat
     */
    public void updateStatistic() {
        try {
            Set<String> kbUuidList = stringRedisTemplate.opsForSet().members(KB_STATISTIC_RECALCULATE_SIGNAL);
            if (CollectionUtils.isEmpty(kbUuidList)) {
                return;
            }
            for (String kbUuid : kbUuidList) {
                try {
                    int embeddingCount = documentSegmentService.countVectorizedByKbUuid(kbUuid);
                    baseMapper.updateStatByUuid(kbUuid, embeddingCount);
                } catch (Exception e) {
                    log.error("Failed to update knowledge base statistics, kbUuid:{}", kbUuid, e);
                } finally {
                    stringRedisTemplate.opsForSet().remove(KB_STATISTIC_RECALCULATE_SIGNAL, kbUuid);
                }
            }
        } catch (Exception e) {
            log.error("updateStatistic execution exception", e);
        }
    }

    private void checkWritePrivilege(Long kbId, String kbUuid) {
        if (null == kbId && StringUtils.isBlank(kbUuid)) {
            throw new BaseException(A_PARAMS_ERROR);
        }
        User user = ThreadContext.getCurrentUser();
        if (null == user) {
            throw new BaseException(A_USER_NOT_EXIST);
        }
        boolean privilege = user.getIsAdmin();
        if (privilege) {
            return;
        }
        LambdaQueryWrapper<KnowledgeBase> wrapper = new LambdaQueryWrapper<>();
        wrapper.eq(KnowledgeBase::getOwnerId, user.getId());
        if (null != kbId) {
            wrapper = wrapper.eq(KnowledgeBase::getId, kbId);
        } else if (StringUtils.isNotBlank(kbUuid)) {
            wrapper = wrapper.eq(KnowledgeBase::getUuid, kbUuid);
        }
        boolean exists = baseMapper.exists(wrapper);
        if (!exists) {
            throw new BaseException(A_USER_NOT_AUTH);
        }
    }

}
