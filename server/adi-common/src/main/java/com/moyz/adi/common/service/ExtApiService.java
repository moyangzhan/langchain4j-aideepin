package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.extension.toolkit.ChainWrappers;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.dto.ApiKeyResp;
import com.moyz.adi.common.entity.*;
import com.moyz.adi.common.entity.Character;
import com.moyz.adi.common.enums.ExtApiResourceType;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.util.HashUtil;
import com.moyz.adi.common.util.UuidUtil;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import org.springframework.stereotype.Service;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.util.List;
import java.util.function.Function;

import static com.moyz.adi.common.enums.ErrorEnum.*;

/**
 * External API Key management service.
 * Supports generating, retrieving (masked), revealing, and validating API keys for characters,
 * knowledge bases, workflows, and user-level resources (draw, mcp).
 */
@Slf4j
@Service
public class ExtApiService {

    public static final String KEY_PREFIX = "ext-";

    @Resource
    private CharacterService characterService;

    @Resource
    private KnowledgeBaseService knowledgeBaseService;

    @Resource
    private WorkflowService workflowService;

    @Resource
    private UserService userService;

    @Resource
    private UserExtApiKeyService userExtApiKeyService;

    // ========== 资源级 API Key 方法 ==========

    /**
     * Generate an API key for the specified resource.
     * The caller must be the resource owner or an admin.
     *
     * @param type resource type
     * @param uuid resource uuid
     * @return ApiKeyResp containing the raw key and masked key
     */
    public ApiKeyResp generateApiKey(String type, String uuid) {
        ExtApiResourceType resourceType = parseTypeOrThrow(type);
        User currentUser = ThreadContext.getCurrentUser();
        String rawKey = KEY_PREFIX + UuidUtil.createToken();
        String encryptedValue = CredentialCipher.encryptIfNeeded(rawKey);

        switch (resourceType) {
            case CHARACTER -> {
                Character character = getCharacterOrThrow(uuid);
                checkOwnership(character.getUserId(), currentUser);
                characterService.lambdaUpdate()
                        .eq(Character::getId, character.getId())
                        .set(Character::getApiKey, encryptedValue)
                        .set(Character::getApiKeyHash, apiKeyHashOf(rawKey))
                        .update();
            }
            case KNOWLEDGE -> {
                KnowledgeBase kb = getKbOrThrow(uuid);
                checkOwnership(kb.getOwnerId(), currentUser);
                knowledgeBaseService.lambdaUpdate()
                        .eq(KnowledgeBase::getId, kb.getId())
                        .set(KnowledgeBase::getApiKey, encryptedValue)
                        .set(KnowledgeBase::getApiKeyHash, apiKeyHashOf(rawKey))
                        .update();
            }
            case WORKFLOW -> {
                Workflow wf = getWfOrThrow(uuid);
                checkOwnership(wf.getUserId(), currentUser);
                ChainWrappers.lambdaUpdateChain(workflowService.getBaseMapper())
                        .eq(Workflow::getId, wf.getId())
                        .set(Workflow::getApiKey, encryptedValue)
                        .set(Workflow::getApiKeyHash, apiKeyHashOf(rawKey))
                        .update();
            }
            default -> throw new BaseException(A_PARAMS_ERROR);
        }

        log.info("API key generated for {} uuid:{}, userId:{}", type, uuid, currentUser.getId());
        return ApiKeyResp.builder()
                .rawKey(rawKey)
                .maskedKey(maskKey(rawKey))
                .build();
    }

    /**
     * Get API key info in masked form.
     *
     * @param type resource type
     * @param uuid resource uuid
     * @return ApiKeyResp with masked key (rawKey is null), or null if no key set
     */
    public ApiKeyResp getApiKeyInfo(String type, String uuid) {
        ExtApiResourceType resourceType = parseTypeOrThrow(type);
        User currentUser = ThreadContext.getCurrentUser();

        boolean canManage = checkOwnershipSilent(resourceType, uuid, currentUser);
        String maskedKey = switch (resourceType) {
            case CHARACTER -> maskedDisplayOf(getCharacterOrThrow(uuid));
            case KNOWLEDGE -> maskedDisplayOf(getKbOrThrow(uuid));
            case WORKFLOW -> maskedDisplayOf(getWfOrThrow(uuid));
            default -> null;
        };
        if (StringUtils.isBlank(maskedKey)) {
            return ApiKeyResp.builder().canManage(canManage).build();
        }
        return ApiKeyResp.builder()
                .rawKey(null)
                .maskedKey(maskedKey)
                .canManage(canManage)
                .build();
    }

    /**
     * Reveal the full API key.
     * The caller must be the resource owner or an admin.
     *
     * @param type resource type
     * @param uuid resource uuid
     * @return ApiKeyResp containing both raw and masked key
     */
    public ApiKeyResp revealApiKey(String type, String uuid) {
        ExtApiResourceType resourceType = parseTypeOrThrow(type);
        User currentUser = ThreadContext.getCurrentUser();

        String encryptedApiKey = resolveApiKey(resourceType, uuid, currentUser);

        if (StringUtils.isBlank(encryptedApiKey)) {
            throw new BaseException(A_API_KEY_NOT_FOUND);
        }

        String rawKey = CredentialCipher.decrypt(encryptedApiKey);
        return ApiKeyResp.builder()
                .rawKey(rawKey)
                .maskedKey(maskKey(rawKey))
                .build();
    }

    /**
     * Validate an API key from an external request.
     * Decrypts stored candidate keys with the full decryption route and compares plaintexts.
     *
     * @param rawKey the API key from the request header
     * @param type resource type
     * @return ValidateResult containing the found entity uuid and the owner user
     */
    public ValidateResult validateApiKey(String rawKey, String type) {
        ExtApiResourceType resourceType = parseTypeOrThrow(type);
        if (StringUtils.isBlank(rawKey) || !rawKey.startsWith(KEY_PREFIX)) {
            throw new BaseException(A_API_KEY_INVALID);
        }

        return switch (resourceType) {
            case CHARACTER -> {
                Character character = findValidatedCharacter(rawKey);
                if (null == character) {
                    throw new BaseException(A_API_KEY_NOT_FOUND);
                }
                yield new ValidateResult(character.getUuid(), requireActiveOwner(character.getUserId()));
            }
            case KNOWLEDGE -> {
                KnowledgeBase kb = findValidatedKnowledgeBase(rawKey);
                if (null == kb) {
                    throw new BaseException(A_API_KEY_NOT_FOUND);
                }
                yield new ValidateResult(kb.getUuid(), requireActiveOwner(kb.getOwnerId()));
            }
            case WORKFLOW -> {
                Workflow wf = findValidatedWorkflow(rawKey);
                if (null == wf) {
                    throw new BaseException(A_API_KEY_NOT_FOUND);
                }
                yield new ValidateResult(wf.getUuid(), requireActiveOwner(wf.getUserId()));
            }
            default -> throw new BaseException(A_PARAMS_ERROR);
        };
    }

    // ========== 用户级 API Key 方法 ==========

    /**
     * 为当前用户生成用户级 API Key
     *
     * @param type 资源类型（draw, mcp）
     * @return ApiKeyResp
     */
    public ApiKeyResp generateUserApiKey(String type) {
        User currentUser = ThreadContext.getCurrentUser();
        String rawKey = KEY_PREFIX + UuidUtil.createToken();
        String encryptedValue = CredentialCipher.encryptIfNeeded(rawKey);

        userExtApiKeyService.saveOrUpdate(currentUser.getId(), type, encryptedValue, apiKeyHashOf(rawKey));

        log.info("User-level API key generated for type:{}, userId:{}", type, currentUser.getId());
        return ApiKeyResp.builder()
                .rawKey(rawKey)
                .maskedKey(maskKey(rawKey))
                .build();
    }

    /**
     * 获取当前用户的用户级 API Key 信息（掩码）
     *
     * @param type 资源类型（draw, mcp）
     * @return ApiKeyResp
     */
    public ApiKeyResp getUserApiKeyInfo(String type) {
        User currentUser = ThreadContext.getCurrentUser();

        UserExtApiKey keyRecord = userExtApiKeyService.getByUserAndType(currentUser.getId(), type);

        if (keyRecord == null || StringUtils.isBlank(keyRecord.getApiKey())) {
            return ApiKeyResp.builder().canManage(true).build();
        }

        String maskedKey = maskedDisplayOf(keyRecord.getApiKey());
        return ApiKeyResp.builder()
                .rawKey(null)
                .maskedKey(maskedKey)
                .canManage(true)
                .build();
    }

    /**
     * 查看当前用户的用户级 API Key 明文
     *
     * @param type 资源类型（draw, mcp）
     * @return ApiKeyResp
     */
    public ApiKeyResp revealUserApiKey(String type) {
        User currentUser = ThreadContext.getCurrentUser();

        UserExtApiKey keyRecord = userExtApiKeyService.getByUserAndType(currentUser.getId(), type);

        if (keyRecord == null || StringUtils.isBlank(keyRecord.getApiKey())) {
            throw new BaseException(A_API_KEY_NOT_FOUND);
        }

        String rawKey = CredentialCipher.decrypt(keyRecord.getApiKey());
        return ApiKeyResp.builder()
                .rawKey(rawKey)
                .maskedKey(maskKey(rawKey))
                .build();
    }

    /**
     * 验证用户级 API Key
     *
     * @param rawKey API Key 明文
     * @param type 资源类型（draw, mcp）
     * @return ValidateResult
     */
    public ValidateResult validateUserApiKey(String rawKey, String type) {
        if (StringUtils.isBlank(rawKey) || !rawKey.startsWith(KEY_PREFIX)) {
            throw new BaseException(A_API_KEY_INVALID);
        }

        UserExtApiKey keyRecord = matchKeyRow(userExtApiKeyService.getByApiKeyHash(type, apiKeyHashOf(rawKey)),
                UserExtApiKey::getApiKey, rawKey);
        if (keyRecord == null) {
            throw new BaseException(A_API_KEY_NOT_FOUND);
        }

        return new ValidateResult(null, requireActiveOwner(keyRecord.getUserId())); // 用户级 API Key 没有 entityUuid
    }

    // ========== Private helpers ==========

    /**
     * 校验 API Key 命中的所有者账号：所有者不可用（不存在、已软删、已冻结或未激活）的一律拒绝
     * <p>
     * Resolves the owner of a matched API key.
     * Owners that are missing, soft-deleted, frozen,
     * or not yet activated are rejected with A_API_KEY_INVALID.
     */
    private User requireActiveOwner(Long userId) {
        User owner = userService.getById(userId);
        if (!userService.isActive(owner)) {
            throw new BaseException(A_API_KEY_INVALID);
        }
        return owner;
    }

    private ExtApiResourceType parseTypeOrThrow(String type) {
        ExtApiResourceType resourceType = ExtApiResourceType.fromValue(type);
        if (null == resourceType) {
            throw new BaseException(A_PARAMS_ERROR);
        }
        return resourceType;
    }

    /**
     * Resolve the encrypted API key for the given resource, checking ownership.
     */
    private String resolveApiKey(ExtApiResourceType resourceType, String uuid, User currentUser) {
        return switch (resourceType) {
            case CHARACTER -> {
                Character character = getCharacterOrThrow(uuid);
                checkOwnership(character.getUserId(), currentUser);
                yield character.getApiKey();
            }
            case KNOWLEDGE -> {
                KnowledgeBase kb = getKbOrThrow(uuid);
                checkOwnership(kb.getOwnerId(), currentUser);
                yield kb.getApiKey();
            }
            case WORKFLOW -> {
                Workflow wf = getWfOrThrow(uuid);
                checkOwnership(wf.getUserId(), currentUser);
                yield wf.getApiKey();
            }
            default -> throw new BaseException(A_PARAMS_ERROR);
        };
    }

    private void checkOwnership(Long resourceUserId, User currentUser) {
        if (!currentUser.getIsAdmin() && !currentUser.getId().equals(resourceUserId)) {
            throw new BaseException(A_USER_NOT_AUTH);
        }
    }

    private boolean checkOwnershipSilent(ExtApiResourceType resourceType, String uuid, User currentUser) {
        if (currentUser.getIsAdmin()) {
            return true;
        }
        Long resourceUserId = switch (resourceType) {
            case CHARACTER -> getCharacterOrThrow(uuid).getUserId();
            case KNOWLEDGE -> getKbOrThrow(uuid).getOwnerId();
            case WORKFLOW -> getWfOrThrow(uuid).getUserId();
            default -> null;
        };
        return currentUser.getId().equals(resourceUserId);
    }

    private Character getCharacterOrThrow(String uuid) {
        return characterService.lambdaQuery()
                .eq(Character::getUuid, uuid)
                .eq(Character::getIsDeleted, false)
                .oneOpt()
                .orElseThrow(() -> new BaseException(A_CHARACTER_NOT_EXIST));
    }

    private KnowledgeBase getKbOrThrow(String uuid) {
        return knowledgeBaseService.lambdaQuery()
                .eq(KnowledgeBase::getUuid, uuid)
                .eq(KnowledgeBase::getIsDeleted, false)
                .oneOpt()
                .orElseThrow(() -> new BaseException(A_DATA_NOT_FOUND));
    }

    private Workflow getWfOrThrow(String uuid) {
        return workflowService.getByUuid(uuid);
    }

    /**
     * Constant-time comparison of the incoming key against the stored value.
     * The stored value is decrypted with the full route first.
     */
    private boolean keyMatches(String rawKey, String storedApiKey) {
        return MessageDigest.isEqual(rawKey.getBytes(StandardCharsets.UTF_8),
                CredentialCipher.decrypt(storedApiKey).getBytes(StandardCharsets.UTF_8));
    }

    /**
     * SHA-256 of the plaintext key, stored for exact-match validation lookups.
     */
    public static String apiKeyHashOf(String rawKey) {
        return HashUtil.sha256(rawKey);
    }

    /**
     * Masked display derived in memory: decrypt the stored key and keep
     * its first 8 characters (including the "ext-" prefix) plus the last 4 characters.
     * Null when no key is stored.
     */
    private String maskedDisplayOf(Character character) {
        return maskedDisplayOf(character.getApiKey());
    }

    private String maskedDisplayOf(KnowledgeBase kb) {
        return maskedDisplayOf(kb.getApiKey());
    }

    private String maskedDisplayOf(Workflow wf) {
        return maskedDisplayOf(wf.getApiKey());
    }

    private String maskedDisplayOf(String storedApiKey) {
        if (StringUtils.isBlank(storedApiKey)) {
            return null;
        }
        return maskKey(CredentialCipher.decrypt(storedApiKey));
    }

    /**
     * Exact-match lookup by api_key_hash; the match is confirmed by decrypting
     * the stored value with the full decryption route and comparing plaintexts.
     */
    private Character findValidatedCharacter(String rawKey) {
        return matchKeyRow(characterService.lambdaQuery()
                .eq(Character::getIsDeleted, false)
                .eq(Character::getApiKeyHash, apiKeyHashOf(rawKey))
                .list(), Character::getApiKey, rawKey);
    }

    private KnowledgeBase findValidatedKnowledgeBase(String rawKey) {
        return matchKeyRow(knowledgeBaseService.lambdaQuery()
                .eq(KnowledgeBase::getIsDeleted, false)
                .eq(KnowledgeBase::getApiKeyHash, apiKeyHashOf(rawKey))
                .list(), KnowledgeBase::getApiKey, rawKey);
    }

    private Workflow findValidatedWorkflow(String rawKey) {
        return matchKeyRow(workflowService.lambdaQuery()
                .eq(Workflow::getIsDeleted, false)
                .eq(Workflow::getApiKeyHash, apiKeyHashOf(rawKey))
                .list(), Workflow::getApiKey, rawKey);
    }

    private <T> T matchKeyRow(List<T> rows, Function<T, String> apiKeyGetter, String rawKey) {
        return rows.stream()
                .filter(item -> StringUtils.isNotBlank(apiKeyGetter.apply(item)))
                .filter(item -> keyMatches(rawKey, apiKeyGetter.apply(item)))
                .findFirst().orElse(null);
    }

    private String maskKey(String rawKey) {
        if (StringUtils.isBlank(rawKey) || rawKey.length() <= 12) {
            return "****";
        }
        return rawKey.substring(0, 8) + "****" + rawKey.substring(rawKey.length() - 4);
    }

    /**
     * Result of API key validation, carrying the entity uuid and the owner user.
     */
    public record ValidateResult(String entityUuid, User ownerUser) {
    }
}
