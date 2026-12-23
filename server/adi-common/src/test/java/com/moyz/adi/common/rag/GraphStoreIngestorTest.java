package com.moyz.adi.common.rag;

import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.entity.DocumentGraphEdge;
import com.moyz.adi.common.entity.DocumentGraphVertex;
import com.moyz.adi.common.service.DocumentGraphProvenanceService;
import com.moyz.adi.common.util.SpringUtil;
import dev.langchain4j.data.document.Metadata;
import dev.langchain4j.data.segment.TextSegment;
import org.apache.commons.lang3.tuple.Triple;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.context.ApplicationContext;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class GraphStoreIngestorTest {

    private GraphStoreIngestor ingestor;
    private DocumentGraphProvenanceService provenanceService;

    @BeforeEach
    void setUp() {
        provenanceService = mock(DocumentGraphProvenanceService.class);
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        when(applicationContext.getBean(DocumentGraphProvenanceService.class))
                .thenReturn(provenanceService);
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
        ingestor = GraphStoreIngestor.builder()
                .graphStore(mock(GraphStore.class))
                .identifyColumns(List.of(AdiConstant.MetadataKey.KB_UUID, AdiConstant.MetadataKey.KB_ITEM_UUID))
                .appendColumns(List.of())
                .build();
    }

    @AfterEach
    void tearDown() {
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    @SuppressWarnings("unchecked")
    void implicitRelationshipEndpointsAreSavedAsEmptyStrings() {
        String response = "(\"relationship\"<|>Alice<|>Bob<|>works with<|>8)";

        ingestor.ingestExtracted(List.of(segment(response)));

        ArgumentCaptor<List<DocumentGraphVertex>> vertexCaptor =
                ArgumentCaptor.forClass(List.class);
        ArgumentCaptor<List<DocumentGraphEdge>> edgeCaptor =
                ArgumentCaptor.forClass(List.class);
        verify(provenanceService).saveContributions(vertexCaptor.capture(), edgeCaptor.capture());

        List<DocumentGraphVertex> vertices = vertexCaptor.getValue();
        assertEquals(2, vertices.size());
        assertEquals("ALICE", vertices.get(0).getName());
        assertEquals("", vertices.get(0).getEntityType());
        assertEquals("", vertices.get(0).getDescription());
        assertEquals("BOB", vertices.get(1).getName());
        assertEquals("", vertices.get(1).getEntityType());
        assertEquals("", vertices.get(1).getDescription());

        DocumentGraphEdge edge = edgeCaptor.getValue().get(0);
        assertEquals("works with", edge.getDescription());
    }

    @Test
    @SuppressWarnings("unchecked")
    void aLaterRichEntityRowReplacesAnEarlierBlankEndpointRow() {
        String response = "(\"relationship\"<|>Alice<|>Bob<|>knows<|>3)##"
                + "(\"entity\"<|>Bob<|>PERSON<|>builder)";

        ingestor.ingestExtracted(List.of(segment(response)));

        ArgumentCaptor<List<DocumentGraphVertex>> vertexCaptor = ArgumentCaptor.forClass(List.class);
        verify(provenanceService).saveContributions(vertexCaptor.capture(), anyList());
        DocumentGraphVertex bob = vertexCaptor.getValue().stream()
                .filter(item -> "BOB".equals(item.getName()))
                .findFirst()
                .orElseThrow();
        assertEquals("PERSON", bob.getEntityType());
        assertEquals("builder", bob.getDescription());
    }

    private static Triple<TextSegment, String, String> segment(String response) {
        Metadata metadata = new Metadata(Map.of(
                AdiConstant.MetadataKey.KB_UUID, "kb-uuid",
                AdiConstant.MetadataKey.KB_ITEM_UUID, "doc-uuid"));
        return Triple.of(TextSegment.from("segment text", metadata), "seg-uuid", response);
    }
}
