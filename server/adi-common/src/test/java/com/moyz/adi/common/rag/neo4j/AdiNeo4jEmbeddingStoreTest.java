package com.moyz.adi.common.rag.neo4j;

import dev.langchain4j.store.embedding.filter.comparison.IsEqualTo;
import org.junit.jupiter.api.Test;
import org.neo4j.cypherdsl.core.renderer.Renderer;

import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Pins the query shape behind the segment backfill scan: the non-blank-text conditions must
 * stay part of the Cypher itself, so cleared nodes (text = '') drop out of the result window
 * and the per-run limit keeps making progress across startups instead of shadowing them.
 */
class AdiNeo4jEmbeddingStoreTest {

    @Test
    void nonBlankTextStatementFiltersClearedNodesInsideTheQuery() {
        var statement = AdiNeo4jEmbeddingStore.buildNonBlankTextStatement(
                "ADI_KB_EMBEDDING", "embedding", "id", new IsEqualTo("kb_uuid", "kb-uuid-1"));
        String cypher = Renderer.getDefaultRenderer().render(statement);

        assertTrue(cypher.contains("node.embedding IS NOT NULL"));
        assertTrue(cypher.contains("node.text IS NOT NULL"));
        assertTrue(cypher.contains("NOT (node.text = '')"));
        assertTrue(cypher.contains("ORDER BY id DESC"));
        assertTrue(cypher.contains("LIMIT $maxResults"));
    }
}
