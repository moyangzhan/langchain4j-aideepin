package com.moyz.adi.common.security.credential;

import com.moyz.adi.common.dto.mcp.McpCommonParam;
import com.moyz.adi.common.dto.mcp.UserMcpCustomizedParam;
import com.moyz.adi.common.entity.Character;
import com.moyz.adi.common.entity.KnowledgeBase;
import com.moyz.adi.common.entity.Mcp;
import com.moyz.adi.common.entity.ModelPlatform;
import com.moyz.adi.common.entity.UserExtApiKey;
import com.moyz.adi.common.entity.UserMcp;
import com.moyz.adi.common.entity.Workflow;
import com.moyz.adi.common.entity.WorkflowComponent;
import com.moyz.adi.common.entity.WorkflowNode;
import com.moyz.adi.common.mapper.CharacterMapper;
import com.moyz.adi.common.mapper.KnowledgeBaseMapper;
import com.moyz.adi.common.mapper.McpMapper;
import com.moyz.adi.common.mapper.UserExtApiKeyMapper;
import com.moyz.adi.common.mapper.UserMcpMapper;
import com.moyz.adi.common.mapper.WorkflowMapper;
import com.moyz.adi.common.mapper.WorkflowNodeMapper;
import com.moyz.adi.common.service.ExtApiService;
import com.moyz.adi.common.service.ModelPlatformService;
import com.moyz.adi.common.service.SysConfigService;
import com.moyz.adi.common.service.WorkflowComponentService;
import com.moyz.adi.common.util.AesUtil;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.workflow.WfComponentNameEnum;
import com.moyz.adi.common.workflow.node.mailsender.MailSendNodeConfig;
import jakarta.annotation.Resource;
import org.apache.commons.lang3.StringUtils;
import org.springframework.stereotype.Service;
import tools.jackson.databind.node.ObjectNode;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;

/**
 * Reports every stored credential surface that fails to decrypt under the active AES key:
 * model platform keys, encrypted sys_config rows, workflow mail node passwords,
 * MCP preset and user parameters, and the four external API key tables.
 * Typically non-empty after the AES key changed and before credentials are re-encrypted.
 * Stateless: every query re-reads and re-probes,
 * so the result clears itself once values are refilled or re-encrypted.
 */
@Service
public class CredentialStatusService {

    public static final String TYPE_MODEL_PLATFORM = "model_platform";
    public static final String TYPE_SYS_CONFIG = "sys_config";
    public static final String TYPE_MAIL_PASSWORD = "mail_password";
    public static final String TYPE_MCP_PRESET_PARAMS = "mcp_preset_params";
    public static final String TYPE_MCP_PARAMS = "mcp_params";
    public static final String TYPE_EXT_API_KEY = "ext_api_key";

    @Resource
    private ModelPlatformService modelPlatformService;
    @Resource
    private SysConfigService sysConfigService;
    @Resource
    private WorkflowComponentService workflowComponentService;
    @Resource
    private WorkflowNodeMapper workflowNodeMapper;
    @Resource
    private McpMapper mcpMapper;
    @Resource
    private UserMcpMapper userMcpMapper;
    @Resource
    private CharacterMapper characterMapper;
    @Resource
    private KnowledgeBaseMapper knowledgeBaseMapper;
    @Resource
    private WorkflowMapper workflowMapper;
    @Resource
    private UserExtApiKeyMapper userExtApiKeyMapper;

    public List<CredentialInvalidItem> listInvalidItems() {
        List<CredentialInvalidItem> items = new ArrayList<>();
        for (ModelPlatform platform : modelPlatformService.listAll()) {
            if (Boolean.TRUE.equals(platform.getCredentialDecryptFailed())) {
                items.add(new CredentialInvalidItem(TYPE_MODEL_PLATFORM, platform.getName()));
            }
        }
        for (String name : sysConfigService.listInvalidEncryptedKeys()) {
            items.add(new CredentialInvalidItem(TYPE_SYS_CONFIG, name));
        }
        if (hasUndecryptableMailPassword()) {
            items.add(new CredentialInvalidItem(TYPE_MAIL_PASSWORD, TYPE_MAIL_PASSWORD));
        }
        if (hasUndecryptableMcpPresetParams()) {
            items.add(new CredentialInvalidItem(TYPE_MCP_PRESET_PARAMS, TYPE_MCP_PRESET_PARAMS));
        }
        if (hasUndecryptableUserMcpParams()) {
            items.add(new CredentialInvalidItem(TYPE_MCP_PARAMS, TYPE_MCP_PARAMS));
        }
        if (hasUndecryptableExtApiKey()) {
            items.add(new CredentialInvalidItem(TYPE_EXT_API_KEY, TYPE_EXT_API_KEY));
        }
        return items;
    }

    private boolean hasUndecryptableMailPassword() {
        Map<Long, String> componentNames = workflowComponentService.list().stream()
                .collect(Collectors.toMap(WorkflowComponent::getId, WorkflowComponent::getName));
        for (WorkflowNode node : workflowNodeMapper.selectList(null)) {
            String componentName = componentNames.get(node.getWorkflowComponentId());
            if (!WfComponentNameEnum.MAIL_SEND.getName().equals(componentName)) {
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
            if (StringUtils.isNotBlank(stored) && mailPasswordFails(stored)) {
                return true;
            }
        }
        return false;
    }

    private boolean hasUndecryptableMcpPresetParams() {
        for (Mcp mcp : mcpMapper.selectList(null)) {
            List<McpCommonParam> params = mcp.getPresetParams();
            if (null == params) {
                continue;
            }
            for (McpCommonParam param : params) {
                if (Boolean.TRUE.equals(param.getEncrypted()) && null != param.getValue()
                        && !decryptsBareCiphertext(String.valueOf(param.getValue()))) {
                    return true;
                }
            }
        }
        return false;
    }

    private boolean hasUndecryptableUserMcpParams() {
        for (UserMcp row : userMcpMapper.selectList(null)) {
            List<UserMcpCustomizedParam> params = row.getMcpCustomizedParams();
            if (null == params) {
                continue;
            }
            for (UserMcpCustomizedParam param : params) {
                if (Boolean.TRUE.equals(param.getEncrypted()) && null != param.getValue()
                        && !decryptsBareCiphertext(String.valueOf(param.getValue()))) {
                    return true;
                }
            }
        }
        return false;
    }

    private boolean hasUndecryptableExtApiKey() {
        for (Character row : characterMapper.selectList(null)) {
            if (extKeyFails(row.getApiKey())) {
                return true;
            }
        }
        for (KnowledgeBase row : knowledgeBaseMapper.selectList(null)) {
            if (extKeyFails(row.getApiKey())) {
                return true;
            }
        }
        for (Workflow row : workflowMapper.selectList(null)) {
            if (extKeyFails(row.getApiKey())) {
                return true;
            }
        }
        for (UserExtApiKey row : userExtApiKeyMapper.selectList(null)) {
            if (extKeyFails(row.getApiKey())) {
                return true;
            }
        }
        return false;
    }

    /**
     * Prefixed values must decrypt; a bare value that fails the legacy decrypt
     * is treated as plaintext, matching the runtime full-route fallback.
     */
    private boolean mailPasswordFails(String stored) {
        boolean prefixed = stored.startsWith(CredentialCipher.PREFIX);
        String body = prefixed ? stored.substring(CredentialCipher.PREFIX.length()) : stored;
        if (decryptsBareCiphertext(body)) {
            return false;
        }
        return prefixed;
    }

    private boolean decryptsBareCiphertext(String stored) {
        try {
            AesUtil.decrypt(stored);
            return true;
        } catch (Exception e) {
            return false;
        }
    }

    private boolean extKeyFails(String stored) {
        if (StringUtils.isBlank(stored)) {
            return false;
        }
        String body = stored.startsWith(CredentialCipher.PREFIX)
                ? stored.substring(CredentialCipher.PREFIX.length())
                : stored;
        if (decryptsBareCiphertext(body)) {
            return false;
        }
        return !stored.startsWith(ExtApiService.KEY_PREFIX);
    }
}
