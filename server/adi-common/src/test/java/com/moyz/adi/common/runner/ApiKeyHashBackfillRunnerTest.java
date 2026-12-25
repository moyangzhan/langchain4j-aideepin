package com.moyz.adi.common.runner;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.entity.Character;
import com.moyz.adi.common.entity.KnowledgeBase;
import com.moyz.adi.common.entity.UserExtApiKey;
import com.moyz.adi.common.entity.Workflow;
import com.moyz.adi.common.mapper.CharacterMapper;
import com.moyz.adi.common.mapper.KnowledgeBaseMapper;
import com.moyz.adi.common.mapper.UserExtApiKeyMapper;
import com.moyz.adi.common.mapper.WorkflowMapper;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.service.CharacterService;
import com.moyz.adi.common.service.ExtApiService;
import com.moyz.adi.common.service.KnowledgeBaseService;
import com.moyz.adi.common.service.UserExtApiKeyService;
import com.moyz.adi.common.service.WorkflowService;
import com.moyz.adi.common.util.AesUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * The upgrade backfill runner derives api_key_hash from the decrypted plaintext of
 * every legacy row and writes them back guarded by id + stored api_key. Values that fail to
 * decrypt are skipped — never guessed from ciphertext — while legacy plaintext keys are
 * recognized by their fixed "ext-" marker.
 */
class ApiKeyHashBackfillRunnerTest {

    private static final String AES_KEY = "0123456789abcdef";
    private static final String RAW_KEY = "ext-test-key";

    private ApiKeyHashBackfillRunner runner;
    private CharacterMapper characterMapper;
    private KnowledgeBaseMapper knowledgeBaseMapper;
    private WorkflowMapper workflowMapper;
    private UserExtApiKeyMapper userExtApiKeyMapper;
    private String previousAesKey;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), Character.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), KnowledgeBase.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), Workflow.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), UserExtApiKey.class);

        previousAesKey = AesUtil.AES_KEY;
        AesUtil.AES_KEY = AES_KEY;

        runner = new ApiKeyHashBackfillRunner();
        characterMapper = mock(CharacterMapper.class);
        knowledgeBaseMapper = mock(KnowledgeBaseMapper.class);
        workflowMapper = mock(WorkflowMapper.class);
        userExtApiKeyMapper = mock(UserExtApiKeyMapper.class);

        CharacterService characterService = new CharacterService();
        ReflectionTestUtils.setField(characterService, "baseMapper", characterMapper);
        ReflectionTestUtils.setField(characterService, "entityClass", Character.class);
        KnowledgeBaseService knowledgeBaseService = new KnowledgeBaseService();
        ReflectionTestUtils.setField(knowledgeBaseService, "baseMapper", knowledgeBaseMapper);
        ReflectionTestUtils.setField(knowledgeBaseService, "entityClass", KnowledgeBase.class);
        WorkflowService workflowService = new WorkflowService();
        ReflectionTestUtils.setField(workflowService, "baseMapper", workflowMapper);
        ReflectionTestUtils.setField(workflowService, "entityClass", Workflow.class);
        UserExtApiKeyService userExtApiKeyService = new UserExtApiKeyService();
        ReflectionTestUtils.setField(userExtApiKeyService, "baseMapper", userExtApiKeyMapper);
        ReflectionTestUtils.setField(userExtApiKeyService, "entityClass", UserExtApiKey.class);

        ReflectionTestUtils.setField(runner, "characterService", characterService);
        ReflectionTestUtils.setField(runner, "knowledgeBaseService", knowledgeBaseService);
        ReflectionTestUtils.setField(runner, "workflowService", workflowService);
        ReflectionTestUtils.setField(runner, "userExtApiKeyService", userExtApiKeyService);
    }

    @AfterEach
    void tearDown() {
        AesUtil.AES_KEY = previousAesKey;
    }

    @Test
    void legacyBareCiphertextRowsGetTheirHashBackfilled() {
        Character character = character(AesUtil.encrypt(RAW_KEY));
        when(characterMapper.selectList(any())).thenReturn(List.of(character));
        when(characterMapper.update(any(), any())).thenReturn(1);

        runner.run(null);

        LambdaUpdateWrapper<Character> wrapper = capturedCharacterUpdate();
        assertBackfilledHash(wrapper, ExtApiService.apiKeyHashOf(RAW_KEY));
    }

    @Test
    void prefixedEncryptedRowsAreDecryptedThroughThePrefixRoute() {
        Character character = character(CredentialCipher.PREFIX + AesUtil.encrypt(RAW_KEY));
        when(characterMapper.selectList(any())).thenReturn(List.of(character));
        when(characterMapper.update(any(), any())).thenReturn(1);

        runner.run(null);

        assertBackfilledHash(capturedCharacterUpdate(), ExtApiService.apiKeyHashOf(RAW_KEY));
    }

    @Test
    void plaintextLegacyKeysAreRecognizedByTheExtMarker() {
        Character character = character(RAW_KEY);
        when(characterMapper.selectList(any())).thenReturn(List.of(character));
        when(characterMapper.update(any(), any())).thenReturn(1);

        runner.run(null);

        assertBackfilledHash(capturedCharacterUpdate(), ExtApiService.apiKeyHashOf(RAW_KEY));
    }

    @Test
    void undecryptableValuesAreSkippedAndNeverWritten() {
        when(characterMapper.selectList(any())).thenReturn(List.of(
                character("not-a-valid-ciphertext"),
                character(AesUtil.encrypt(RAW_KEY))));
        when(characterMapper.update(any(), any())).thenReturn(1);

        runner.run(null);

        verify(characterMapper, times(1)).update(any(), any());
        assertBackfilledHash(capturedCharacterUpdate(), ExtApiService.apiKeyHashOf(RAW_KEY));
    }

    @Test
    void wrongAesKeySkipsRowsInsteadOfWritingGarbage() {
        Character character = character(AesUtil.encrypt(RAW_KEY));
        when(characterMapper.selectList(any())).thenReturn(List.of(character));
        AesUtil.AES_KEY = "fedcba9876543210";

        runner.run(null);

        verify(characterMapper, never()).update(any(), any());
    }

    @Test
    void everySurfaceIsSwept() {
        when(characterMapper.selectList(any())).thenReturn(List.of(character(AesUtil.encrypt(RAW_KEY))));
        when(knowledgeBaseMapper.selectList(any())).thenReturn(List.of(knowledgeBase()));
        when(workflowMapper.selectList(any())).thenReturn(List.of(workflow()));
        when(userExtApiKeyMapper.selectList(any())).thenReturn(List.of(userKey()));
        when(characterMapper.update(any(), any())).thenReturn(1);
        when(knowledgeBaseMapper.update(any(), any())).thenReturn(1);
        when(workflowMapper.update(any(), any())).thenReturn(1);
        when(userExtApiKeyMapper.update(any(), any())).thenReturn(1);

        runner.run(null);

        verify(characterMapper, times(1)).update(any(), any());
        verify(knowledgeBaseMapper, times(1)).update(any(), any());
        verify(workflowMapper, times(1)).update(any(), any());
        verify(userExtApiKeyMapper, times(1)).update(any(), any());
    }

    @Test
    void backfilledRowsAreGuardedByTheStoredApiKey() {
        Character character = character(AesUtil.encrypt(RAW_KEY));
        when(characterMapper.selectList(any())).thenReturn(List.of(character));
        when(characterMapper.update(any(), any())).thenReturn(1);

        runner.run(null);

        LambdaUpdateWrapper<Character> wrapper = capturedCharacterUpdate();
        assertTrue(wrapper.getSqlSegment().contains("api_key"), wrapper.getSqlSegment());
        assertTrue(wrapper.getParamNameValuePairs().containsValue(character.getApiKey()),
                String.valueOf(wrapper.getParamNameValuePairs()));
    }

    private LambdaUpdateWrapper<Character> capturedCharacterUpdate() {
        ArgumentCaptor<LambdaUpdateWrapper<Character>> captor = ArgumentCaptor.forClass(LambdaUpdateWrapper.class);
        verify(characterMapper).update(any(), captor.capture());
        return captor.getValue();
    }

    private void assertBackfilledHash(LambdaUpdateWrapper<Character> wrapper, String hash) {
        String sqlSet = wrapper.getSqlSet();
        assertTrue(sqlSet.contains("api_key_hash"), sqlSet);
        assertTrue(wrapper.getParamNameValuePairs().containsValue(hash), String.valueOf(wrapper.getParamNameValuePairs()));
    }

    private Character character(String storedApiKey) {
        Character character = new Character();
        character.setId(1L);
        character.setApiKey(storedApiKey);
        return character;
    }

    private KnowledgeBase knowledgeBase() {
        KnowledgeBase kb = new KnowledgeBase();
        kb.setId(2L);
        kb.setApiKey(AesUtil.encrypt(RAW_KEY));
        return kb;
    }

    private Workflow workflow() {
        Workflow workflow = new Workflow();
        workflow.setId(3L);
        workflow.setApiKey(AesUtil.encrypt(RAW_KEY));
        return workflow;
    }

    private UserExtApiKey userKey() {
        UserExtApiKey key = new UserExtApiKey();
        key.setId(4L);
        key.setApiKey(AesUtil.encrypt(RAW_KEY));
        return key;
    }
}
