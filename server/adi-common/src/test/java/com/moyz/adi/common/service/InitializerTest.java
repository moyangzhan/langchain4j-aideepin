package com.moyz.adi.common.service;

import com.moyz.adi.common.config.AdiProperties;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.entity.SysConfig;
import com.moyz.adi.common.file.AliyunOssFileHelper;
import com.moyz.adi.common.rag.GraphStore;
import com.moyz.adi.common.util.AesUtil;
import com.moyz.adi.common.util.LocalCache;
import dev.langchain4j.data.segment.TextSegment;
import dev.langchain4j.model.embedding.EmbeddingModel;
import dev.langchain4j.store.embedding.EmbeddingStore;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;
import org.springframework.test.util.ReflectionTestUtils;

import java.nio.file.Path;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;

/**
 * The AES key is validated at startup (blank,
 * placeholder and wrong-length keys are all rejected),
 * and assigned before sys config and model platforms are loaded,
 * because both steps decrypt credentials on the way in.
 */
class InitializerTest {

    private static final String AES_KEY = "0123456789abcdef";

    private Initializer initializer;
    private AdiProperties adiProperties;
    private SysConfigService sysConfigService;
    private AiModelService aiModelService;
    private String previousAesKey;

    @TempDir
    Path tempDir;

    @BeforeEach
    void setUp() {
        previousAesKey = AesUtil.AES_KEY;
        adiProperties = new AdiProperties();
        adiProperties.setEncrypt(new AdiProperties.Encrypt());
        initializer = new Initializer();
        ReflectionTestUtils.setField(initializer, "adiProperties", adiProperties);
        sysConfigService = mock(SysConfigService.class);
        aiModelService = mock(AiModelService.class);
        ReflectionTestUtils.setField(initializer, "sysConfigService", sysConfigService);
        ReflectionTestUtils.setField(initializer, "aiModelService", aiModelService);
        ReflectionTestUtils.setField(initializer, "aliyunOssFileHelper", mock(AliyunOssFileHelper.class));
        ReflectionTestUtils.setField(initializer, "kbGraphStore", mock(GraphStore.class));
        ReflectionTestUtils.setField(initializer, "kbEmbeddingStore", embedStore());
        ReflectionTestUtils.setField(initializer, "semanticEmbeddingStore", embedStore());
        ReflectionTestUtils.setField(initializer, "episodicEmbeddingStore", embedStore());
        ReflectionTestUtils.setField(initializer, "embeddingModel", mock(EmbeddingModel.class));
    }

    @AfterEach
    void tearDown() {
        AesUtil.AES_KEY = previousAesKey;
        LocalCache.CONFIGS.clear();
    }

    @Test
    void blankKeyIsRejected() {
        adiProperties.getEncrypt().setAesKey("");

        assertThrows(RuntimeException.class, () -> initializer.initAesKey());
    }

    @Test
    void ymlDefaultKeyIsRejected() {
        adiProperties.getEncrypt().setAesKey("Ap9da0CopbjiKGc1");

        assertThrows(RuntimeException.class, () -> initializer.initAesKey());
    }

    @Test
    void dockerPlaceholderKeyIsRejected() {
        adiProperties.getEncrypt().setAesKey("your-16-char-key");

        assertThrows(RuntimeException.class, () -> initializer.initAesKey());
    }

    @Test
    void keyShorterThan16BytesIsRejected() {
        adiProperties.getEncrypt().setAesKey("short");

        RuntimeException exception = assertThrows(RuntimeException.class, () -> initializer.initAesKey());
        assertTrue(exception.getMessage().contains("16 bytes"));
    }

    @Test
    void keyLongerThan16BytesIsRejected() {
        adiProperties.getEncrypt().setAesKey("0123456789abcdef0");

        assertThrows(RuntimeException.class, () -> initializer.initAesKey());
    }

    @Test
    void validKeyIsAssignedToAesUtil() {
        adiProperties.getEncrypt().setAesKey(AES_KEY);

        initializer.initAesKey();

        assertEquals(AES_KEY, AesUtil.AES_KEY);
    }

    @Test
    void aesKeyIsAssignedBeforeConfigAndModelsAreLoaded() {
        adiProperties.getEncrypt().setAesKey(AES_KEY);
        LocalCache.CONFIGS.put(AdiConstant.SysConfigKey.DEFAULT_LOCALE, "zh-CN");
        setFilePaths();
        final String[] keyAtLoad = {null};
        doAnswer(inv -> {
            keyAtLoad[0] = AesUtil.AES_KEY;
            return null;
        }).when(sysConfigService).loadAndCache();

        initializer.init();

        assertNotNull(keyAtLoad[0]);
        assertEquals(AES_KEY, keyAtLoad[0]);
        InOrder order = inOrder(sysConfigService, aiModelService);
        order.verify(sysConfigService).loadAndCache();
        order.verify(aiModelService).init();
    }

    @Test
    void missingModelOutputUrlAclRowIsInsertedWithTheDefaultPolicy() {
        LocalCache.CONFIGS.put(AdiConstant.SysConfigKey.DEFAULT_LOCALE, "zh-CN");

        initializer.initModelOutputUrlAcl();

        ArgumentCaptor<SysConfig> captor = ArgumentCaptor.forClass(SysConfig.class);
        verify(sysConfigService).save(captor.capture());
        assertEquals(AdiConstant.SysConfigKey.MODEL_OUTPUT_URL_ACL, captor.getValue().getName());
        assertEquals("{\"acl_request_scope\":\"public\",\"acl_allow_protocols\":[\"http\",\"https\"],"
                        + "\"acl_allow_hosts\":[],\"acl_allow_ports\":[],\"acl_deny_hosts\":[],"
                        + "\"acl_deny_ports\":[]}",
                captor.getValue().getValue());
        verify(sysConfigService).loadAndCache();
    }

    @Test
    void presentModelOutputUrlAclRowIsLeftUntouched() {
        LocalCache.CONFIGS.put(AdiConstant.SysConfigKey.MODEL_OUTPUT_URL_ACL, "{}");

        initializer.initModelOutputUrlAcl();

        verify(sysConfigService, never()).save(any(SysConfig.class));
    }

    private void setFilePaths() {
        ReflectionTestUtils.setField(initializer, "imagePath", tempDir.resolve("images").toString());
        ReflectionTestUtils.setField(initializer, "tmpImagePath", tempDir.resolve("tmp-images").toString());
        ReflectionTestUtils.setField(initializer, "thumbnailsPath", tempDir.resolve("thumbnails").toString());
        ReflectionTestUtils.setField(initializer, "filePath", tempDir.resolve("files").toString());
        ReflectionTestUtils.setField(initializer, "chatMemoryPath", tempDir.resolve("chat-memory").toString());
    }

    private EmbeddingStore<TextSegment> embedStore() {
        return mock(EmbeddingStore.class);
    }
}
