package com.moyz.adi.common.security.credential;

import com.moyz.adi.common.dto.mcp.McpCommonParam;
import com.moyz.adi.common.dto.mcp.UserMcpCustomizedParam;
import com.moyz.adi.common.entity.Character;
import com.moyz.adi.common.entity.KnowledgeBase;
import com.moyz.adi.common.entity.Mcp;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.enums.SysLogScene;
import com.moyz.adi.common.entity.ModelPlatform;
import com.moyz.adi.common.entity.SysConfig;
import com.moyz.adi.common.entity.UserExtApiKey;
import com.moyz.adi.common.entity.UserMcp;
import com.moyz.adi.common.entity.Workflow;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.CharacterMapper;
import com.moyz.adi.common.mapper.KnowledgeBaseMapper;
import com.moyz.adi.common.mapper.McpMapper;
import com.moyz.adi.common.mapper.ModelPlatformMapper;
import com.moyz.adi.common.mapper.SysConfigMapper;
import com.moyz.adi.common.mapper.UserExtApiKeyMapper;
import com.moyz.adi.common.mapper.UserMcpMapper;
import com.moyz.adi.common.mapper.WorkflowMapper;
import com.moyz.adi.common.mapper.WorkflowNodeMapper;
import com.moyz.adi.common.service.ExtApiService;
import com.moyz.adi.common.service.SysConfigService;
import com.moyz.adi.common.service.SysLogService;
import com.moyz.adi.common.service.WorkflowComponentService;
import com.moyz.adi.common.util.AesUtil;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.workflow.WfComponentNameEnum;
import com.moyz.adi.common.workflow.node.mailsender.MailSendNodeConfig;
import io.micrometer.common.util.StringUtils;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;
import tools.jackson.databind.node.ObjectNode;

import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.BiConsumer;
import java.util.function.Function;
import java.util.stream.Collectors;

/**
 * Re-encrypts stored credentials from the previous AES key to the active one.
 * A stored value is rewritten only when it decrypts successfully under the old key;
 * anything else (plaintext, already re-encrypted, undecryptable) is left untouched,
 * so the sweep is idempotent and safe to re-run.
 * Rows are updated one by one without a wrapping transaction,
 * so an interrupted sweep simply continues on the next run.
 * The same detection runs without writes as a preview,
 * so the scope can be confirmed before anything is touched.
 */
@Slf4j
@Service
public class CredentialReEncryptService {

    @Resource
    private ModelPlatformMapper modelPlatformMapper;
    @Resource
    private SysConfigMapper sysConfigMapper;
    @Resource
    private WorkflowNodeMapper workflowNodeMapper;
    @Resource
    private WorkflowComponentService workflowComponentService;
    @Resource
    private UserMcpMapper userMcpMapper;
    @Resource
    private McpMapper mcpMapper;
    @Resource
    private CharacterMapper characterMapper;
    @Resource
    private KnowledgeBaseMapper knowledgeBaseMapper;
    @Resource
    private WorkflowMapper workflowMapper;
    @Resource
    private UserExtApiKeyMapper userExtApiKeyMapper;
    @Resource
    private SysLogService sysLogService;
    @Resource
    private CredentialChangeMonitor credentialChangeMonitor;
    @Resource
    private SysConfigService sysConfigService;

    /**
     * Counts what the sweep would rewrite, per surface, without touching any row.
     */
    public CredentialReEncryptResult preview(String oldKey) {
        validateOldKey(oldKey);
        return run(oldKey, false);
    }

    public CredentialReEncryptResult reencrypt(String oldKey) {
        validateOldKey(oldKey);
        long start = System.currentTimeMillis();
        CredentialReEncryptResult result;
        try {
            result = run(oldKey, true);
        } catch (RuntimeException e) {
            String reason = e.getClass().getSimpleName() + (null == e.getMessage() ? "" : (": " + e.getMessage()));
            sysLogService.recordForCurrentUser(SysLogScene.CREDENTIAL_REENCRYPT, null, null,
                    "re-encryption failed before completion: " + reason,
                    (int) (System.currentTimeMillis() - start));
            throw e;
        }
        log.info("Credential re-encryption finished, model platforms:{}, sys configs:{}, mail passwords:{}, mcp params:{}, ext api keys:{}, skipped:{}, failed:{}",
                result.getModelPlatforms(), result.getSysConfigs(), result.getMailPasswords(),
                result.getMcpParams(), result.getExtApiKeys(), result.getSkipped(), result.getFailed());
        sysLogService.recordForCurrentUser(SysLogScene.CREDENTIAL_REENCRYPT, null, null,
                "reencrypted=" + result.getTotal()
                        + " model_platforms=" + result.getModelPlatforms()
                        + " sys_configs=" + result.getSysConfigs()
                        + " mail_passwords=" + result.getMailPasswords()
                        + " mcp_params=" + result.getMcpParams()
                        + " ext_api_keys=" + result.getExtApiKeys()
                        + " skipped=" + result.getSkipped()
                        + " failed=" + result.getFailed(),
                (int) (System.currentTimeMillis() - start));
        try {
            for (String key : SysConfigService.ENCRYPTED_CONFIG_KEYS) {
                sysConfigService.refreshAndNotify(key);
            }
        } catch (Exception e) {
            log.warn("Failed to refresh the sys config caches after re-encryption", e);
        }
        credentialChangeMonitor.refreshAfterReEncryption();
        return result;
    }

    private void validateOldKey(String oldKey) {
        if (StringUtils.isBlank(oldKey) || oldKey.getBytes(StandardCharsets.UTF_8).length != 16) {
            throw new BaseException(ErrorEnum.A_OLD_AES_KEY_INVALID);
        }
        if (oldKey.equals(AesUtil.AES_KEY)) {
            throw new BaseException(ErrorEnum.A_OLD_AES_KEY_SAME_AS_CURRENT);
        }
    }

    private CredentialReEncryptResult run(String oldKey, boolean write) {
        String newKey = AesUtil.AES_KEY;
        SweepCounts counts = new SweepCounts();
        CredentialReEncryptResult result = new CredentialReEncryptResult();
        result.setModelPlatforms(sweepModelPlatformKeys(oldKey, newKey, write, counts));
        result.setSysConfigs(sweepSysConfigs(oldKey, newKey, write, counts));
        result.setMailPasswords(sweepMailPasswords(oldKey, newKey, write, counts));
        result.setMcpParams(sweepMcpParams(oldKey, newKey, write, counts)
                + sweepMcpPresetParams(oldKey, newKey, write, counts));
        result.setExtApiKeys(sweepExtApiKeys(oldKey, newKey, write, counts));
        result.setSkipped(counts.skipped);
        result.setFailed(counts.failed);
        return result;
    }

    private int sweepModelPlatformKeys(String oldKey, String newKey, boolean write, SweepCounts counts) {
        int reencrypted = 0;
        for (ModelPlatform platform : modelPlatformMapper.selectList(null)) {
            String rewritten = rewritePrefixedValue(platform.getApiKey(), oldKey, newKey, counts);
            if (null == rewritten) {
                continue;
            }
            if (write) {
                ModelPlatform update = new ModelPlatform();
                update.setId(platform.getId());
                update.setApiKey(rewritten);
                modelPlatformMapper.updateById(update);
            }
            reencrypted++;
        }
        return reencrypted;
    }

    private int sweepSysConfigs(String oldKey, String newKey, boolean write, SweepCounts counts) {
        Set<String> encryptedKeys = SysConfigService.ENCRYPTED_CONFIG_KEYS;
        int reencrypted = 0;
        for (SysConfig row : sysConfigMapper.selectList(null)) {
            if (!encryptedKeys.contains(row.getName())) {
                continue;
            }
            String rewritten = rewritePrefixedValue(row.getValue(), oldKey, newKey, counts);
            if (null == rewritten) {
                continue;
            }
            if (write) {
                SysConfig update = new SysConfig();
                update.setId(row.getId());
                update.setValue(rewritten);
                sysConfigMapper.updateById(update);
            }
            reencrypted++;
        }
        return reencrypted;
    }

    private int sweepMailPasswords(String oldKey, String newKey, boolean write, SweepCounts counts) {
        Map<Long, String> componentNames = workflowComponentService.list().stream()
                .collect(Collectors.toMap(WorkflowComponent::getId, WorkflowComponent::getName));
        int reencrypted = 0;
        for (WorkflowNode node : workflowNodeMapper.selectList(null)) {
            if (!WfComponentNameEnum.MAIL_SEND.getName().equals(componentNames.get(node.getWorkflowComponentId()))) {
                continue;
            }
            ObjectNode config = node.getNodeConfig();
            if (null == config) {
                continue;
            }
            MailSendNodeConfig mailConfig = JsonUtil.fromJson(config, MailSendNodeConfig.class);
            if (null == mailConfig || null == mailConfig.getSender()) {
                continue;
            }
            String stored = mailConfig.getSender().getPassword();
            if (StringUtils.isBlank(stored)) {
                continue;
            }
            String plain = decryptForSweep(stored, oldKey, newKey, counts, stored.startsWith(CredentialCipher.PREFIX), true);
            if (null == plain) {
                continue;
            }
            if (write) {
                MailSendNodeConfig updatedConfig = JsonUtil.fromJson(config, MailSendNodeConfig.class);
                updatedConfig.getSender().setPassword(CredentialCipher.PREFIX + AesUtil.encrypt(plain, newKey));
                WorkflowNode update = new WorkflowNode();
                update.setId(node.getId());
                update.setNodeConfig((ObjectNode) JsonUtil.classToJsonNode(updatedConfig));
                workflowNodeMapper.updateById(update);
            }
            reencrypted++;
        }
        return reencrypted;
    }

    private int sweepMcpParams(String oldKey, String newKey, boolean write, SweepCounts counts) {
        int reencrypted = 0;
        for (UserMcp row : userMcpMapper.selectList(null)) {
            List<UserMcpCustomizedParam> params = row.getMcpCustomizedParams();
            if (null == params) {
                continue;
            }
            boolean changed = false;
            for (UserMcpCustomizedParam param : params) {
                if (!Boolean.TRUE.equals(param.getEncrypted()) || null == param.getValue()) {
                    continue;
                }
                String plain = decryptForSweep(String.valueOf(param.getValue()), oldKey, newKey, counts, false, false);
                if (null == plain) {
                    continue;
                }
                if (write) {
                    param.setValue(AesUtil.encrypt(plain, newKey));
                }
                changed = true;
                reencrypted++;
            }
            if (changed && write) {
                UserMcp update = new UserMcp();
                update.setId(row.getId());
                update.setMcpCustomizedParams(params);
                userMcpMapper.updateById(update);
            }
        }
        return reencrypted;
    }

    private int sweepMcpPresetParams(String oldKey, String newKey, boolean write, SweepCounts counts) {
        int reencrypted = 0;
        for (Mcp row : mcpMapper.selectList(null)) {
            List<McpCommonParam> params = row.getPresetParams();
            if (null == params) {
                continue;
            }
            boolean changed = false;
            for (McpCommonParam param : params) {
                if (!Boolean.TRUE.equals(param.getEncrypted()) || null == param.getValue()) {
                    continue;
                }
                String plain = decryptForSweep(String.valueOf(param.getValue()), oldKey, newKey, counts, false, false);
                if (null == plain) {
                    continue;
                }
                if (write) {
                    param.setValue(AesUtil.encrypt(plain, newKey));
                }
                changed = true;
                reencrypted++;
            }
            if (changed && write) {
                Mcp update = new Mcp();
                update.setId(row.getId());
                update.setPresetParams(params);
                mcpMapper.updateById(update);
            }
        }
        return reencrypted;
    }

    private int sweepExtApiKeys(String oldKey, String newKey, boolean write, SweepCounts counts) {
        int reencrypted = 0;
        reencrypted += sweepExtKeyColumn(characterMapper.selectList(null), Character::getApiKey,
                (row, newValue) -> {
                    Character update = new Character();
                    update.setId(row.getId());
                    update.setApiKey(newValue);
                    characterMapper.updateById(update);
                }, oldKey, newKey, write, counts);
        reencrypted += sweepExtKeyColumn(knowledgeBaseMapper.selectList(null), KnowledgeBase::getApiKey,
                (row, newValue) -> {
                    KnowledgeBase update = new KnowledgeBase();
                    update.setId(row.getId());
                    update.setApiKey(newValue);
                    knowledgeBaseMapper.updateById(update);
                }, oldKey, newKey, write, counts);
        reencrypted += sweepExtKeyColumn(workflowMapper.selectList(null), Workflow::getApiKey,
                (row, newValue) -> {
                    Workflow update = new Workflow();
                    update.setId(row.getId());
                    update.setApiKey(newValue);
                    workflowMapper.updateById(update);
                }, oldKey, newKey, write, counts);
        reencrypted += sweepExtKeyColumn(userExtApiKeyMapper.selectList(null), UserExtApiKey::getApiKey,
                (row, newValue) -> {
                    UserExtApiKey update = new UserExtApiKey();
                    update.setId(row.getId());
                    update.setApiKey(newValue);
                    userExtApiKeyMapper.updateById(update);
                }, oldKey, newKey, write, counts);
        return reencrypted;
    }

    private <T> int sweepExtKeyColumn(List<T> rows, Function<T, String> getter,
                                      BiConsumer<T, String> updater, String oldKey, String newKey,
                                      boolean write, SweepCounts counts) {
        int reencrypted = 0;
        for (T row : rows) {
            String stored = getter.apply(row);
            if (StringUtils.isBlank(stored)) {
                continue;
            }
            String plain = decryptForSweep(stored, oldKey, newKey, counts,
                    stored.startsWith(CredentialCipher.PREFIX), false);
            if (null == plain) {
                continue;
            }
            if (!plain.startsWith(ExtApiService.KEY_PREFIX)) {
                counts.skipped++;
                continue;
            }
            if (write) {
                updater.accept(row, CredentialCipher.PREFIX + AesUtil.encrypt(plain, newKey));
            }
            reencrypted++;
        }
        return reencrypted;
    }

    /**
     * Decrypts an in-scope value for classification:
     * 1. plaintext means the row is already re-encrypted;
     * 2. a skipped count means it already decrypts under the active key, or, for bare
     *    mail-node values only, it is treated as plaintext the way the runtime fallback does;
     * 3. a failed count means neither key opens it, so the value needs a manual check
     *    (MCP parameters and external API keys are hard-decrypted at runtime,
     *    without a plaintext fallback).
     */
    private String decryptForSweep(String stored, String oldKey, String newKey, SweepCounts counts,
                                   boolean prefixed, boolean bareFailureSkipped) {
        String body = prefixed ? stored.substring(CredentialCipher.PREFIX.length()) : stored;
        String plain = decryptWithKey(body, oldKey);
        if (null != plain) {
            return plain;
        }
        if (null != decryptWithKey(body, newKey) || (bareFailureSkipped && !prefixed)) {
            counts.skipped++;
        } else {
            counts.failed++;
        }
        return null;
    }

    /**
     * Decrypts the stored value with the old key and returns it re-encrypted under the new key;
     * returns null otherwise, with the outcome counted.
     */
    private String rewritePrefixedValue(String stored, String oldKey, String newKey, SweepCounts counts) {
        if (StringUtils.isBlank(stored) || !stored.startsWith(CredentialCipher.PREFIX)) {
            return null;
        }
        String plain = decryptForSweep(stored, oldKey, newKey, counts, true, false);
        return null == plain ? null : CredentialCipher.PREFIX + AesUtil.encrypt(plain, newKey);
    }

    private String decryptWithKey(String value, String key) {
        try {
            return AesUtil.decrypt(value, key);
        } catch (Exception e) {
            return null;
        }
    }

    private static class SweepCounts {
        private int skipped;
        private int failed;
    }
}
