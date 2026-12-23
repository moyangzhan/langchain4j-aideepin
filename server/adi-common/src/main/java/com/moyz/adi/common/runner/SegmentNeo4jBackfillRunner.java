package com.moyz.adi.common.runner;

import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.entity.DocumentSegment;
import com.moyz.adi.common.entity.KnowledgeBase;
import com.moyz.adi.common.rag.neo4j.AdiNeo4jEmbeddingStore;
import com.moyz.adi.common.service.DocumentSegmentService;
import com.moyz.adi.common.service.KnowledgeBaseService;
import com.moyz.adi.common.util.UuidUtil;
import dev.langchain4j.data.segment.TextSegment;
import dev.langchain4j.store.embedding.EmbeddingMatch;
import dev.langchain4j.store.embedding.EmbeddingSearchResult;
import dev.langchain4j.store.embedding.EmbeddingStore;
import dev.langchain4j.store.embedding.filter.comparison.IsEqualTo;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import org.springframework.beans.factory.annotation.Qualifier;
import org.springframework.boot.ApplicationArguments;
import org.springframework.boot.ApplicationRunner;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.stereotype.Component;
import org.springframework.util.CollectionUtils;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Compatibility code: one-off data backfill for the v3.30.0 segment refactor.
 * It is the Neo4j counterpart of the pgvector backfill in
 * db_migration/013_segment_refactor.sql (Section 3), which must be applied first.
 * <p>
 * Scope:
 * 1. New installs, pgvector deployments, and deployments already on v3.30.0+:
 *    nothing to migrate.
 * 2. Upgrades from v3.29.0 or earlier to v3.30.0+ on the Neo4j vector backend:
 *    enable adi.upgrade.segment-neo4j-backfill=true once (off by default).
 * <p>
 * Purpose: the segment refactor made adi_document_segment the source of truth for segment content,
 * turning vector nodes into a pure retrieval index with their text blanked.
 * SQL scripts cannot reach Neo4j data, so this runner performs the same move at startup.
 * <p>
 * Behavior: for each knowledge base, queries Neo4j for vector nodes that still carry
 * non-blank text, materializes that text into text-mode rows of adi_document_segment
 * (keeping the original embedding_id so retrieval links stay intact), then blanks the node text.
 * The non-blank check is part of the query, so the {@link #SCAN_LIMIT_PER_KB} cap applies per run:
 * cleared nodes drop out of the next query and later startups make progress.
 * <p>
 * Safety: node text is the only content source for legacy nodes, and blanking it is irreversible.
 * Rows are inserted first; only rows confirmed by re-querying the relational table after saveBatch
 * are blanked, so an insert failure aborts the run before anything is blanked.
 * Idempotent and crash-recoverable: nodes whose text is already blank never match the query;
 * existing rows are not inserted again, and a run interrupted between insert and blanking
 * is completed by the next startup's re-query.
 * <p>
 * Removal: once repeated startups log 0 inserted / 0 cleared
 * and the Neo4j count of residual text nodes returns 0
 * (MATCH (n) WHERE n.text IS NOT NULL AND n.text &lt;&gt; '' RETURN count(n),
 * with labels and property names as configured in AdiNeo4jEmbeddingStore),
 * disable the switch (adi.upgrade.segment-neo4j-backfill=false) or simply delete this class;
 * a full cleanup also removes the switch from the deployment env.
 */
@Slf4j
@Component
@ConditionalOnProperty(value = "adi.vector-database", havingValue = "neo4j")
@ConditionalOnProperty(value = "adi.upgrade.segment-neo4j-backfill", havingValue = "true")
public class SegmentNeo4jBackfillRunner implements ApplicationRunner {

    private static final int SCAN_LIMIT_PER_KB = 10_000;

    @Resource
    @Qualifier("kbEmbeddingStore")
    private EmbeddingStore<TextSegment> kbEmbeddingStore;

    @Resource
    private KnowledgeBaseService knowledgeBaseService;

    @Resource
    private DocumentSegmentService documentSegmentService;

    @Override
    public void run(ApplicationArguments args) {
        try {
            backfill();
        } catch (Exception e) {
            log.error("Segment neo4j backfill failed; relational tables may be incomplete for legacy nodes", e);
        }
    }

    private void backfill() {
        AdiNeo4jEmbeddingStore store = (AdiNeo4jEmbeddingStore) kbEmbeddingStore;
        List<KnowledgeBase> knowledgeBases = knowledgeBaseService.lambdaQuery()
                .select(KnowledgeBase::getUuid)
                .eq(KnowledgeBase::getIsDeleted, false)
                .list();
        for (KnowledgeBase kb : knowledgeBases) {
            EmbeddingSearchResult<TextSegment> searchResult = store.searchNonBlankTextByMetadata(
                    new IsEqualTo(AdiConstant.MetadataKey.KB_UUID, kb.getUuid()), SCAN_LIMIT_PER_KB);
            if (searchResult.matches().size() >= SCAN_LIMIT_PER_KB) {
                log.warn("Segment neo4j backfill hit the per-run cap ({}) for kb {}: text nodes are still pending, "
                        + "the remaining ones are backfilled on the following startups", SCAN_LIMIT_PER_KB, kb.getUuid());
            }
            List<DocumentSegment> rows = new ArrayList<>();
            List<String> backfilledIds = new ArrayList<>();
            Map<String, Integer> nextPosByDoc = new HashMap<>();
            for (EmbeddingMatch<TextSegment> match : searchResult.matches()) {
                String text = match.embedded().text();
                String docUuid = match.embedded().metadata().getString(AdiConstant.MetadataKey.KB_ITEM_UUID);
                if (StringUtils.isBlank(text) || StringUtils.isBlank(docUuid) || StringUtils.isBlank(match.embeddingId())) {
                    continue;
                }
                DocumentSegment row = new DocumentSegment();
                row.setUuid(UuidUtil.createShort());
                row.setKbUuid(kb.getUuid());
                row.setDocUuid(docUuid);
                row.setPosition(nextPosByDoc.merge(docUuid, 1, Integer::sum) - 1);
                row.setContent(text);
                row.setHitCount(0);
                row.setEmbeddingId(match.embeddingId());
                row.setSource(AdiConstant.SegmentSource.DOC);
                rows.add(row);
                backfilledIds.add(match.embeddingId());
            }
            if (CollectionUtils.isEmpty(rows)) {
                continue;
            }
            Set<String> existing = listConfirmedEmbeddingIds(backfilledIds);
            List<DocumentSegment> toInsert = rows.stream()
                    .filter(row -> !existing.contains(row.getEmbeddingId()))
                    .toList();
            if (!toInsert.isEmpty()) {
                documentSegmentService.saveBatch(toInsert);
            }
            Set<String> confirmed = listConfirmedEmbeddingIds(backfilledIds);
            List<String> toClear = backfilledIds.stream()
                    .filter(confirmed::contains)
                    .toList();
            if (!toClear.isEmpty()) {
                store.clearText(toClear);
            }
            log.info("Segment neo4j backfill for kb {}: {} segments inserted, {} node texts cleared",
                    kb.getUuid(), toInsert.size(), toClear.size());
        }
    }

    /**
     * Returns the given embedding ids that already have a matching adi_document_segment row.
     */
    private Set<String> listConfirmedEmbeddingIds(List<String> embeddingIds) {
        return new HashSet<>(documentSegmentService.listByEmbeddingIds(embeddingIds).stream()
                .map(DocumentSegment::getEmbeddingId)
                .toList());
    }
}
