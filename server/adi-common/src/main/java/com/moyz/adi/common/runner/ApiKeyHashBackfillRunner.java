package com.moyz.adi.common.runner;

import com.baomidou.mybatisplus.extension.toolkit.ChainWrappers;
import com.moyz.adi.common.entity.Character;
import com.moyz.adi.common.entity.KnowledgeBase;
import com.moyz.adi.common.entity.UserExtApiKey;
import com.moyz.adi.common.entity.Workflow;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.service.CharacterService;
import com.moyz.adi.common.service.ExtApiService;
import com.moyz.adi.common.service.KnowledgeBaseService;
import com.moyz.adi.common.service.UserExtApiKeyService;
import com.moyz.adi.common.service.WorkflowService;
import com.moyz.adi.common.util.AesUtil;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import org.springframework.boot.ApplicationArguments;
import org.springframework.boot.ApplicationRunner;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.stereotype.Component;

import java.util.List;
import java.util.function.Function;

/**
 * Compatibility code: one-off data backfill for the v3.35.0 credential encryption change.
 * The api_key_hash column is added by db_migration/022_encrypt_credentials.sql (Section 3),
 * which must be applied first.
 * <p>
 * Scope:
 * 1. New installs and deployments already on v3.35.0+: nothing to backfill.
 * 2. Upgrades from v3.34.0 or earlier to v3.35.0+ with external API keys in use:
 *    enable adi.upgrade.api-key-hash-backfill=true once (off by default).
 * <p>
 * Purpose: backfills api_key_hash for external API key rows written before the column existed.
 * These keys fail validation until the backfill completes.
 * <p>
 * Behavior: scans all four external API key tables, including soft-deleted rows.
 * Rows with a non-blank api_key and an empty api_key_hash are decrypted to derive the hash;
 * writes are guarded by row id and stored api_key,
 * so a concurrent key regeneration is never overwritten.
 * <p>
 * Safety: values that cannot be decrypted (a changed AES key) are skipped,
 * never hashed from ciphertext.
 * Legacy plaintext keys, identified by their "ext-" prefix, are hashed directly.
 * Idempotent: backfilled rows no longer match the empty-hash scan, so reruns do no work.
 * <p>
 * Removal: once a startup logs zero backfilled rows for all four tables,
 * disable the switch (adi.upgrade.api-key-hash-backfill=false) or simply delete this class;
 * a full cleanup also removes the switch from the deployment env.
 */
@Slf4j
@Component
@ConditionalOnProperty(value = "adi.upgrade.api-key-hash-backfill", havingValue = "true")
public class ApiKeyHashBackfillRunner implements ApplicationRunner {

    @Resource
    private CharacterService characterService;

    @Resource
    private KnowledgeBaseService knowledgeBaseService;

    @Resource
    private WorkflowService workflowService;

    @Resource
    private UserExtApiKeyService userExtApiKeyService;

    @Override
    public void run(ApplicationArguments args) {
        try {
            backfill();
        } catch (Exception e) {
            log.error("API key hash backfill failed; keys without api_key_hash cannot be validated", e);
        }
    }

    private void backfill() {
        TableResult characters = backfillTable(
                characterService.lambdaQuery()
                        .eq(Character::getApiKeyHash, "")
                        .ne(Character::getApiKey, "")
                        .list(),
                Character::getApiKey,
                (row, hash) -> characterService.lambdaUpdate()
                        .eq(Character::getId, row.getId())
                        .eq(Character::getApiKey, row.getApiKey())
                        .set(Character::getApiKeyHash, hash)
                        .update());
        TableResult knowledgeBases = backfillTable(
                knowledgeBaseService.lambdaQuery()
                        .eq(KnowledgeBase::getApiKeyHash, "")
                        .ne(KnowledgeBase::getApiKey, "")
                        .list(),
                KnowledgeBase::getApiKey,
                (row, hash) -> knowledgeBaseService.lambdaUpdate()
                        .eq(KnowledgeBase::getId, row.getId())
                        .eq(KnowledgeBase::getApiKey, row.getApiKey())
                        .set(KnowledgeBase::getApiKeyHash, hash)
                        .update());
        TableResult workflows = backfillTable(
                workflowService.lambdaQuery()
                        .eq(Workflow::getApiKeyHash, "")
                        .ne(Workflow::getApiKey, "")
                        .list(),
                Workflow::getApiKey,
                (row, hash) -> ChainWrappers.lambdaUpdateChain(workflowService.getBaseMapper())
                        .eq(Workflow::getId, row.getId())
                        .eq(Workflow::getApiKey, row.getApiKey())
                        .set(Workflow::getApiKeyHash, hash)
                        .update());
        TableResult userKeys = backfillTable(
                userExtApiKeyService.lambdaQuery()
                        .eq(UserExtApiKey::getApiKeyHash, "")
                        .ne(UserExtApiKey::getApiKey, "")
                        .list(),
                UserExtApiKey::getApiKey,
                (row, hash) -> userExtApiKeyService.lambdaUpdate()
                        .eq(UserExtApiKey::getId, row.getId())
                        .eq(UserExtApiKey::getApiKey, row.getApiKey())
                        .set(UserExtApiKey::getApiKeyHash, hash)
                        .update());
        log.info("API key hash backfill done: character={}, knowledgeBase={}, workflow={}, userKey={} "
                        + "backfilled, {} skipped (undecryptable, likely a changed AES key)",
                characters.backfilled(), knowledgeBases.backfilled(), workflows.backfilled(),
                userKeys.backfilled(),
                characters.skipped() + knowledgeBases.skipped() + workflows.skipped() + userKeys.skipped());
    }

    private <T> TableResult backfillTable(List<T> rows, Function<T, String> apiKeyGetter,
                                              HashWriter<T> write) {
        int backfilled = 0;
        int skipped = 0;
        for (T row : rows) {
            String hash = deriveHash(apiKeyGetter.apply(row));
            if (null == hash) {
                skipped++;
                continue;
            }
            if (write.write(row, hash)) {
                backfilled++;
            }
        }
        return new TableResult(backfilled, skipped);
    }

    /**
     * Returns the api_key_hash for a stored value via the full decryption route;
     * null when the value is neither decryptable nor a legacy plaintext key.
     */
    private String deriveHash(String stored) {
        if (StringUtils.isBlank(stored)) {
            return null;
        }
        String plain;
        try {
            if (stored.startsWith(CredentialCipher.PREFIX)) {
                plain = AesUtil.decrypt(stored.substring(CredentialCipher.PREFIX.length()));
            } else {
                plain = AesUtil.decrypt(stored);
            }
        } catch (Exception e) {
            plain = stored.startsWith(ExtApiService.KEY_PREFIX) ? stored : null;
        }
        return null == plain ? null : ExtApiService.apiKeyHashOf(plain);
    }

    private record TableResult(int backfilled, int skipped) {
    }

    private interface HashWriter<T> {
        boolean write(T row, String hash);
    }
}
