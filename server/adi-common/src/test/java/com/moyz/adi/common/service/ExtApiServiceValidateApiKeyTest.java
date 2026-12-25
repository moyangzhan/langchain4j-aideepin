package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.dto.ApiKeyResp;
import com.moyz.adi.common.entity.Character;
import com.moyz.adi.common.entity.KnowledgeBase;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.entity.UserExtApiKey;
import com.moyz.adi.common.entity.Workflow;
import com.moyz.adi.common.enums.UserStatusEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.CharacterMapper;
import com.moyz.adi.common.mapper.KnowledgeBaseMapper;
import com.moyz.adi.common.mapper.WorkflowMapper;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.util.AesUtil;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * An external API key acts on behalf of the account that owns the resource.
 * Once that account is deleted, every key shape issued for it is rejected,
 * resource-level (character / knowledge base / workflow) included,
 * while a live owner keeps validating.
 * <p>
 * 外部 API Key 代所有者账号行使权限：所有者账号已软删时，角色 / 知识库 / 工作流的资源级 Key 一律失效；所有者正常时照常通过。
 */
class ExtApiServiceValidateApiKeyTest {

    private static final String RAW_KEY = "ext-test-key";
    private static final String AES_KEY = "0123456789abcdef";
    private static final long OWNER_ID = 42L;
    private static final String RESOURCE_UUID = "resource-uuid";

    private ExtApiService extApiService;
    private UserService userService;
    private UserExtApiKeyService userExtApiKeyService;
    private CharacterMapper characterMapper;
    private KnowledgeBaseMapper knowledgeBaseMapper;
    private WorkflowMapper workflowMapper;
    private String previousAesKey;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), Character.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), KnowledgeBase.class);
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), Workflow.class);

        previousAesKey = AesUtil.AES_KEY;
        AesUtil.AES_KEY = AES_KEY;

        extApiService = new ExtApiService();
        userService = mock(UserService.class);
        characterMapper = mock(CharacterMapper.class);
        knowledgeBaseMapper = mock(KnowledgeBaseMapper.class);
        workflowMapper = mock(WorkflowMapper.class);

        CharacterService characterService = new CharacterService();
        ReflectionTestUtils.setField(characterService, "baseMapper", characterMapper);
        ReflectionTestUtils.setField(characterService, "entityClass", Character.class);
        KnowledgeBaseService knowledgeBaseService = new KnowledgeBaseService();
        ReflectionTestUtils.setField(knowledgeBaseService, "baseMapper", knowledgeBaseMapper);
        ReflectionTestUtils.setField(knowledgeBaseService, "entityClass", KnowledgeBase.class);
        WorkflowService workflowService = new WorkflowService();
        ReflectionTestUtils.setField(workflowService, "baseMapper", workflowMapper);
        ReflectionTestUtils.setField(workflowService, "entityClass", Workflow.class);

        ReflectionTestUtils.setField(extApiService, "characterService", characterService);
        ReflectionTestUtils.setField(extApiService, "knowledgeBaseService", knowledgeBaseService);
        ReflectionTestUtils.setField(extApiService, "workflowService", workflowService);
        ReflectionTestUtils.setField(extApiService, "userService", userService);
        when(userService.isActive(any())).thenCallRealMethod();
        userExtApiKeyService = mock(UserExtApiKeyService.class);
        ReflectionTestUtils.setField(extApiService, "userExtApiKeyService", userExtApiKeyService);

        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any()))
                .thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
    }

    @AfterEach
    void tearDown() {
        AesUtil.AES_KEY = previousAesKey;
        ThreadContext.unload();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void characterKeyOfADeletedAccountIsRejected() {
        when(characterMapper.selectList(any())).thenReturn(List.of(character(OWNER_ID)));
        when(userService.getById(OWNER_ID)).thenReturn(user(OWNER_ID, true));

        assertInvalidKey("character");
    }

    @Test
    void knowledgeBaseKeyOfADeletedAccountIsRejected() {
        when(knowledgeBaseMapper.selectList(any())).thenReturn(List.of(knowledgeBase(OWNER_ID)));
        when(userService.getById(OWNER_ID)).thenReturn(user(OWNER_ID, true));

        assertInvalidKey("knowledge");
    }

    @Test
    void workflowKeyOfADeletedAccountIsRejected() {
        when(workflowMapper.selectList(any())).thenReturn(List.of(workflow(OWNER_ID)));
        when(userService.getById(OWNER_ID)).thenReturn(user(OWNER_ID, true));

        assertInvalidKey("workflow");
    }

    @Test
    void characterKeyOfAnActiveAccountStillResolves() {
        when(characterMapper.selectList(any())).thenReturn(List.of(character(OWNER_ID)));
        when(userService.getById(OWNER_ID)).thenReturn(user(OWNER_ID, false));

        ExtApiService.ValidateResult result = extApiService.validateApiKey(RAW_KEY, "character");

        assertEquals(RESOURCE_UUID, result.entityUuid());
        assertNotNull(result.ownerUser());
    }

    @Test
    void characterKeyOfAFrozenAccountIsRejected() {
        when(characterMapper.selectList(any())).thenReturn(List.of(character(OWNER_ID)));
        when(userService.getById(OWNER_ID)).thenReturn(user(OWNER_ID, UserStatusEnum.FREEZE));

        assertInvalidKey("character");
    }

    @Test
    void characterKeyOfAnUnactivatedAccountIsRejected() {
        when(characterMapper.selectList(any())).thenReturn(List.of(character(OWNER_ID)));
        when(userService.getById(OWNER_ID)).thenReturn(user(OWNER_ID, UserStatusEnum.WAIT_CONFIRM));

        assertInvalidKey("character");
    }

    @Test
    void userLevelKeyOfAFrozenAccountIsRejected() {
        when(userExtApiKeyService.getByApiKeyHash("draw", ExtApiService.apiKeyHashOf(RAW_KEY))).thenReturn(List.of(userLevelKey(OWNER_ID)));
        when(userService.getById(OWNER_ID)).thenReturn(user(OWNER_ID, UserStatusEnum.FREEZE));

        BaseException exception = assertThrows(BaseException.class,
                () -> extApiService.validateUserApiKey(RAW_KEY, "draw"));
        assertEquals("A0063", exception.getCode());
    }

    @Test
    void userLevelKeyCandidateSharingTheHashIsMatchedOnTheFullKey() {
        UserExtApiKey colliding = userLevelKey(99L, "ext-other-key");
        UserExtApiKey matching = userLevelKey(OWNER_ID);
        when(userExtApiKeyService.getByApiKeyHash("draw", ExtApiService.apiKeyHashOf(RAW_KEY))).thenReturn(List.of(colliding, matching));
        when(userService.getById(OWNER_ID)).thenReturn(user(OWNER_ID, false));

        ExtApiService.ValidateResult result = extApiService.validateUserApiKey(RAW_KEY, "draw");

        assertEquals(OWNER_ID, result.ownerUser().getId());
    }

    @Test
    void userLevelKeyHashHitWithADifferentFullKeyIsRejected() {
        UserExtApiKey colliding = userLevelKey(99L, "ext-other-key");
        when(userExtApiKeyService.getByApiKeyHash("draw", ExtApiService.apiKeyHashOf(RAW_KEY))).thenReturn(List.of(colliding));

        BaseException exception = assertThrows(BaseException.class,
                () -> extApiService.validateUserApiKey(RAW_KEY, "draw"));
        assertEquals("A0062", exception.getCode());
    }

    @Test
    void maskedCharacterKeyInfoKeepsFirstEightAndLastFourCharacters() {
        String rawKey = "ext-1234567890abcdef";
        when(characterMapper.selectOne(any())).thenReturn(character(OWNER_ID, rawKey));
        ThreadContext.setCurrentUser(user(OWNER_ID, false));

        ApiKeyResp resp = extApiService.getApiKeyInfo("character", RESOURCE_UUID);

        assertEquals("ext-1234****cdef", resp.getMaskedKey());
    }

    @Test
    void maskedUserLevelKeyInfoKeepsFirstEightAndLastFourCharacters() {
        String rawKey = "ext-1234567890abcdef";
        when(userExtApiKeyService.getByUserAndType(OWNER_ID, "draw")).thenReturn(userLevelKey(OWNER_ID, rawKey));
        ThreadContext.setCurrentUser(user(OWNER_ID, false));

        ApiKeyResp resp = extApiService.getUserApiKeyInfo("draw");

        assertEquals("ext-1234****cdef", resp.getMaskedKey());
    }

    @Test
    void generateCharacterKeyWritesHashAlongsideTheCiphertext() {
        ThreadContext.setCurrentUser(user(OWNER_ID, false));
        when(characterMapper.selectOne(any())).thenReturn(character(OWNER_ID));
        when(characterMapper.update(any(), any())).thenReturn(1);

        ApiKeyResp resp = extApiService.generateApiKey("character", RESOURCE_UUID);

        ArgumentCaptor<LambdaUpdateWrapper> captor = ArgumentCaptor.forClass(LambdaUpdateWrapper.class);
        verify(characterMapper).update(any(), captor.capture());
        assertGeneratedPreview(captor.getValue(), resp.getRawKey());
    }

    @Test
    void generateKnowledgeBaseKeyWritesHashAlongsideTheCiphertext() {
        ThreadContext.setCurrentUser(user(OWNER_ID, false));
        when(knowledgeBaseMapper.selectOne(any())).thenReturn(knowledgeBase(OWNER_ID));
        when(knowledgeBaseMapper.update(any(), any())).thenReturn(1);

        ApiKeyResp resp = extApiService.generateApiKey("knowledge", RESOURCE_UUID);

        ArgumentCaptor<LambdaUpdateWrapper> captor = ArgumentCaptor.forClass(LambdaUpdateWrapper.class);
        verify(knowledgeBaseMapper).update(any(), captor.capture());
        assertGeneratedPreview(captor.getValue(), resp.getRawKey());
    }

    @Test
    void generateWorkflowKeyWritesHashAlongsideTheCiphertext() {
        ThreadContext.setCurrentUser(user(OWNER_ID, false));
        when(workflowMapper.selectOne(any())).thenReturn(workflow(OWNER_ID));
        when(workflowMapper.update(any(), any())).thenReturn(1);

        ApiKeyResp resp = extApiService.generateApiKey("workflow", RESOURCE_UUID);

        ArgumentCaptor<LambdaUpdateWrapper> captor = ArgumentCaptor.forClass(LambdaUpdateWrapper.class);
        verify(workflowMapper).update(any(), captor.capture());
        assertGeneratedPreview(captor.getValue(), resp.getRawKey());
    }

    @Test
    void generateUserLevelKeyWritesHashAlongsideTheCiphertext() {
        ThreadContext.setCurrentUser(user(OWNER_ID, false));

        ApiKeyResp resp = extApiService.generateUserApiKey("draw");

        ArgumentCaptor<String> encryptedCaptor = ArgumentCaptor.forClass(String.class);
        ArgumentCaptor<String> hashCaptor = ArgumentCaptor.forClass(String.class);
        verify(userExtApiKeyService).saveOrUpdate(eq(OWNER_ID), eq("draw"),
                encryptedCaptor.capture(), hashCaptor.capture());
        assertEquals(ExtApiService.apiKeyHashOf(resp.getRawKey()), hashCaptor.getValue());
        assertEquals(resp.getRawKey(), CredentialCipher.decrypt(encryptedCaptor.getValue()));
    }

    private void assertGeneratedPreview(LambdaUpdateWrapper<?> wrapper, String rawKey) {
        String sqlSet = wrapper.getSqlSet();
        assertTrue(sqlSet.contains("api_key_hash"), sqlSet);
        assertTrue(wrapper.getParamNameValuePairs().containsValue(ExtApiService.apiKeyHashOf(rawKey)),
                String.valueOf(wrapper.getParamNameValuePairs()));
        assertEquals(36, rawKey.length());
        assertTrue(rawKey.startsWith("ext-"));
        assertTrue(rawKey.matches("ext-[0-9a-f]{32}"));
    }

    private void assertInvalidKey(String type) {
        BaseException exception = assertThrows(BaseException.class, () -> extApiService.validateApiKey(RAW_KEY, type));
        assertEquals("A0063", exception.getCode());
    }

    private Character character(Long ownerId) {
        return character(ownerId, RAW_KEY);
    }

    private Character character(Long ownerId, String rawKey) {
        Character character = new Character();
        character.setId(1L);
        character.setUuid(RESOURCE_UUID);
        character.setUserId(ownerId);
        character.setApiKey(AesUtil.encrypt(rawKey));
        character.setApiKeyHash(ExtApiService.apiKeyHashOf(rawKey));
        return character;
    }

    private KnowledgeBase knowledgeBase(Long ownerId) {
        KnowledgeBase knowledgeBase = new KnowledgeBase();
        knowledgeBase.setUuid(RESOURCE_UUID);
        knowledgeBase.setOwnerId(ownerId);
        knowledgeBase.setApiKey(AesUtil.encrypt(RAW_KEY));
        knowledgeBase.setApiKeyHash(ExtApiService.apiKeyHashOf(RAW_KEY));
        return knowledgeBase;
    }

    private Workflow workflow(Long ownerId) {
        Workflow workflow = new Workflow();
        workflow.setUuid(RESOURCE_UUID);
        workflow.setUserId(ownerId);
        workflow.setApiKey(AesUtil.encrypt(RAW_KEY));
        workflow.setApiKeyHash(ExtApiService.apiKeyHashOf(RAW_KEY));
        return workflow;
    }

    private User user(Long id, boolean deleted) {
        User user = new User();
        user.setId(id);
        user.setName("user-" + id);
        user.setIsDeleted(deleted);
        user.setIsAdmin(false);
        user.setUserStatus(UserStatusEnum.NORMAL);
        return user;
    }

    private User user(Long id, UserStatusEnum status) {
        User user = user(id, false);
        user.setUserStatus(status);
        return user;
    }

    private UserExtApiKey userLevelKey(Long ownerId) {
        return userLevelKey(ownerId, RAW_KEY);
    }

    private UserExtApiKey userLevelKey(Long ownerId, String rawKey) {
        UserExtApiKey key = new UserExtApiKey();
        key.setId(1L);
        key.setUserId(ownerId);
        key.setResourceType("draw");
        key.setApiKey(AesUtil.encrypt(rawKey));
        key.setApiKeyHash(ExtApiService.apiKeyHashOf(rawKey));
        return key;
    }
}
