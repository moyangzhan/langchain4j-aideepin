package com.moyz.adi.common.enums;

import com.moyz.adi.common.cosntant.AdiConstant;
import lombok.AllArgsConstructor;
import lombok.Getter;
import lombok.extern.slf4j.Slf4j;

import java.util.Arrays;

/**
 * Scene vocabulary stored in adi_sys_log.scene.
 * Variants collect the currently known scenes; add a variant when a new scene is introduced.
 * SERVER_STARTUP and SERVER_SHUTDOWN mark one startup or shutdown row per instance.
 */
@Slf4j
@Getter
@AllArgsConstructor
public enum SysLogScene {

    CREDENTIAL_REENCRYPT("credential_reencrypt"),
    SERVER_STARTUP("server_startup"),
    SERVER_SHUTDOWN("server_shutdown"),
    DEEPSEEK_SETTING("sys_config:" + AdiConstant.SysConfigKey.DEEPSEEK_SETTING),
    OPENAI_SETTING("sys_config:" + AdiConstant.SysConfigKey.OPENAI_SETTING),
    DASHSCOPE_SETTING("sys_config:" + AdiConstant.SysConfigKey.DASHSCOPE_SETTING),
    OLLAMA_SETTING("sys_config:" + AdiConstant.SysConfigKey.OLLAMA_SETTING),
    SILICONFLOW_SETTING("sys_config:" + AdiConstant.SysConfigKey.SILICONFLOW_SETTING),
    GOOGLE_SETTING("sys_config:" + AdiConstant.SysConfigKey.GOOGLE_SETTING),
    REQUEST_TEXT_RATE_LIMIT("sys_config:" + AdiConstant.SysConfigKey.REQUEST_TEXT_RATE_LIMIT),
    REQUEST_IMAGE_RATE_LIMIT("sys_config:" + AdiConstant.SysConfigKey.REQUEST_IMAGE_RATE_LIMIT),
    CHARACTER_MAX_NUM("sys_config:" + AdiConstant.SysConfigKey.CHARACTER_MAX_NUM),
    QUOTA_BY_TOKEN_DAILY("sys_config:" + AdiConstant.SysConfigKey.QUOTA_BY_TOKEN_DAILY),
    QUOTA_BY_TOKEN_MONTHLY("sys_config:" + AdiConstant.SysConfigKey.QUOTA_BY_TOKEN_MONTHLY),
    QUOTA_BY_REQUEST_DAILY("sys_config:" + AdiConstant.SysConfigKey.QUOTA_BY_REQUEST_DAILY),
    QUOTA_BY_REQUEST_MONTHLY("sys_config:" + AdiConstant.SysConfigKey.QUOTA_BY_REQUEST_MONTHLY),
    QUOTA_BY_IMAGE_DAILY("sys_config:" + AdiConstant.SysConfigKey.QUOTA_BY_IMAGE_DAILY),
    QUOTA_BY_IMAGE_MONTHLY("sys_config:" + AdiConstant.SysConfigKey.QUOTA_BY_IMAGE_MONTHLY),
    QUOTA_BY_QA_ASK_DAILY("sys_config:" + AdiConstant.SysConfigKey.QUOTA_BY_QA_ASK_DAILY),
    STORAGE_LOCATION("sys_config:" + AdiConstant.SysConfigKey.STORAGE_LOCATION),
    OSS_ALI("sys_config:" + AdiConstant.SysConfigKey.STORAGE_LOCATION_ALI_OSS),
    ASR_SETTING("sys_config:" + AdiConstant.SysConfigKey.ASR_SETTING),
    TTS_SETTING("sys_config:" + AdiConstant.SysConfigKey.TTS_SETTING),
    DEFAULT_LOCALE("sys_config:" + AdiConstant.SysConfigKey.DEFAULT_LOCALE),
    FILE_GC_ENABLED("sys_config:" + AdiConstant.SysConfigKey.FILE_GC_ENABLED),
    MODEL_OUTPUT_URL_ACL("sys_config:" + AdiConstant.SysConfigKey.MODEL_OUTPUT_URL_ACL),
    DEFAULT_SCENE("sys_config");

    private static final String SYS_CONFIG_PREFIX = "sys_config:";

    private final String key;

    /**
     * Returns the scene whose key matches sys_config:<configKey>,
     * or DEFAULT_SCENE when no variant matches.
     */
    public static SysLogScene getBySysConfigKey(String configKey) {
        SysLogScene scene = Arrays.stream(values())
                .filter(item -> item.key.equals(SYS_CONFIG_PREFIX + configKey))
                .findFirst()
                .orElse(null);
        if (null == scene) {
            log.warn("No SysLogScene variant for sys_config key '{}', using DEFAULT_SCENE", configKey);
            return DEFAULT_SCENE;
        }
        return scene;
    }
}
