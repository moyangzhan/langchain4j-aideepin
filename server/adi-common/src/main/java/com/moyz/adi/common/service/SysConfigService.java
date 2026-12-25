package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.baomidou.mybatisplus.spring.service.impl.ServiceImpl;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.dto.SysConfigDto;
import com.moyz.adi.common.dto.SysConfigEditDto;
import com.moyz.adi.common.dto.SysConfigSearchReq;
import com.moyz.adi.common.entity.SysConfig;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.enums.SysLogScene;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.file.AliyunOssFileHelper;
import com.moyz.adi.common.mapper.SysConfigMapper;
import com.moyz.adi.common.security.credential.CredentialChangeMonitor;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.LocalCache;
import com.moyz.adi.common.util.MPPageUtil;
import com.moyz.adi.common.vo.RequestRateLimit;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.springframework.stereotype.Service;

import java.util.ArrayList;
import java.util.List;
import java.util.Set;

@Slf4j
@Service
public class SysConfigService extends ServiceImpl<SysConfigMapper, SysConfig> {

    /**
     * adi_sys_config rows whose value is a credential and is stored encrypted.
     */
    public static final Set<String> ENCRYPTED_CONFIG_KEYS = Set.of(
            AdiConstant.SysConfigKey.STORAGE_LOCATION_ALI_OSS,
            AdiConstant.SysConfigKey.GOOGLE_SETTING);

    @Resource
    private AliyunOssFileHelper aliyunOssFileHelper;
    @Resource
    private SysLogService sysLogService;

    public void loadAndCache() {
        List<SysConfig> configsFromDB = this.lambdaQuery().eq(SysConfig::getIsDeleted, false).list();
        if (LocalCache.CONFIGS.isEmpty()) {
            configsFromDB.forEach(item -> LocalCache.CONFIGS.put(item.getName(), decryptValue(item.getName(), item.getValue())));
        } else {
            //remove deleted config
            List<String> deletedKeys = new ArrayList<>();
            LocalCache.CONFIGS.forEach((k, v) -> {
                boolean deleted = configsFromDB.stream().noneMatch(sysConfig -> sysConfig.getName().equals(k));
                if (deleted) {
                    deletedKeys.add(k);
                }
            });
            if (!deletedKeys.isEmpty()) {
                deletedKeys.forEach(LocalCache.CONFIGS::remove);
            }

            //add or update config
            for (SysConfig item : configsFromDB) {
                String key = item.getName();
                LocalCache.CONFIGS.put(key, decryptValue(key, item.getValue()));
            }
        }
        LocalCache.TEXT_RATE_LIMIT_CONFIG = JsonUtil.fromJson(LocalCache.CONFIGS.get(AdiConstant.SysConfigKey.REQUEST_TEXT_RATE_LIMIT), RequestRateLimit.class);
        LocalCache.IMAGE_RATE_LIMIT_CONFIG = JsonUtil.fromJson(LocalCache.CONFIGS.get(AdiConstant.SysConfigKey.REQUEST_IMAGE_RATE_LIMIT), RequestRateLimit.class);
        LocalCache.TEXT_RATE_LIMIT_CONFIG.setType(RequestRateLimit.TYPE_TEXT);
        LocalCache.IMAGE_RATE_LIMIT_CONFIG.setType(RequestRateLimit.TYPE_IMAGE);

        aliyunOssFileHelper.reload();
    }

    public int edit(SysConfigEditDto sysConfigDto) {
        LambdaQueryWrapper<SysConfig> lambdaQueryWrapper = new LambdaQueryWrapper<>();
        lambdaQueryWrapper.eq(SysConfig::getName, sysConfigDto.getName());
        lambdaQueryWrapper.eq(SysConfig::getIsDeleted, false);
        SysConfig existOne = baseMapper.selectOne(lambdaQueryWrapper);
        if (null == existOne) {
            throw new BaseException(ErrorEnum.A_DATA_NOT_FOUND);
        }
        if (decryptFails(existOne.getName(), existOne.getValue())
                && StringUtils.isBlank(sysConfigDto.getValue())) {
            throw new BaseException(ErrorEnum.A_CREDENTIAL_DECRYPT_FAILED_REFILL);
        }
        SysConfig updateOne = new SysConfig();
        updateOne.setId(existOne.getId());
        updateOne.setValue(encryptValue(sysConfigDto.getName(), sysConfigDto.getValue()));
        long start = System.currentTimeMillis();
        int ret = baseMapper.updateById(updateOne);
        long duration = System.currentTimeMillis() - start;

        if (ret > 0) {
            SysLogScene scene = SysLogScene.getBySysConfigKey(sysConfigDto.getName());
            String remark = SysLogScene.DEFAULT_SCENE == scene ? "config: " + sysConfigDto.getName() : null;
            sysLogService.recordForCurrentUser(scene, existOne.getValue(), updateOne.getValue(), remark, (int) duration);
        }

        loadAndCache();

        return ret;
    }

    public boolean softDelete(Long id) {
        SysConfig sysConfig = new SysConfig();
        sysConfig.setIsDeleted(true);
        sysConfig.setId(id);
        int ret = baseMapper.updateById(sysConfig);

        loadAndCache();
        return ret > 0;
    }

    public int getCharacterMaxNum() {
        String maxNum = LocalCache.CONFIGS.get(AdiConstant.SysConfigKey.CHARACTER_MAX_NUM);
        return Integer.parseInt(maxNum);
    }

    public static String getByKey(String key) {
        return LocalCache.CONFIGS.get(key);
    }

    /**
     * 按 key 直查数据库（不经 LocalCache），键不存在返回 null。
     * 供每轮一次的低频消费（如 GC 开关）：一次廉价查询换「落库即对下一轮生效」+跨实例零传播延迟；
     * 每请求高频消费的配置仍走本地缓存。
     * <p>
     * Read a config straight from the database (bypassing LocalCache); a missing key yields null.
     * For low-frequency consumers (e.g. the GC switch, once per job round): one cheap query buys
     * "effective on the next round after save" with zero cross-instance propagation lag;
     * per-request configs keep using the local cache.
     * </p>
     */
    public String getRawByKey(String key) {
        return this.lambdaQuery()
                .eq(SysConfig::getName, key)
                .eq(SysConfig::getIsDeleted, false)
                .last("limit 1")
                .oneOpt()
                .map(item -> decryptValue(key, item.getValue()))
                .orElse(null);
    }

    public static Integer getIntByKey(String key, int defaultValue) {
        String val = LocalCache.CONFIGS.get(key);
        if (null != val) {
            return Integer.parseInt(val);
        }
        return defaultValue;
    }


    public Page<SysConfigDto> search(SysConfigSearchReq searchReq, Integer currentPage, Integer pageSize) {
        LambdaQueryWrapper<SysConfig> wrapper = new LambdaQueryWrapper<>();
        if (StringUtils.isNotBlank(searchReq.getKeyword())) {
            wrapper.like(SysConfig::getName, searchReq.getKeyword());
        }
        if (CollectionUtils.isNotEmpty(searchReq.getNames())) {
            wrapper.in(SysConfig::getName, searchReq.getNames());
        }
        wrapper.eq(SysConfig::getIsDeleted, false);
        Page<SysConfig> page = baseMapper.selectPage(new Page<>(currentPage, pageSize), wrapper);
        Page<SysConfigDto> result = new Page<>();
        Page<SysConfigDto> converted = MPPageUtil.convertToPage(page, result, SysConfigDto.class);
        converted.getRecords().forEach(item -> {
            if (decryptFails(item.getName(), item.getValue())) {
                item.setCredentialDecryptFailed(true);
            }
            item.setValue(decryptValue(item.getName(), item.getValue()));
        });
        return converted;
    }

    private static String decryptValue(String name, String value) {
        if (!ENCRYPTED_CONFIG_KEYS.contains(name)) {
            return value;
        }
        try {
            return CredentialCipher.decryptIfPrefixed(value);
        } catch (Exception e) {
            log.error("Sys config {} failed to decrypt, set blank until it is refilled or re-encrypted, "
                    + "the AES key may have been changed", name, e);
            CredentialChangeMonitor.notifyDecryptFailure();
            return "";
        }
    }

    /**
     * Whether the stored value of an encrypted config row fails to decrypt.
     * A value that is blank or unprefixed is plaintext by definition,
     * so it never counts as invalid.
     */
    private static boolean decryptFails(String name, String value) {
        if (!ENCRYPTED_CONFIG_KEYS.contains(name)
                || StringUtils.isBlank(value)
                || !value.startsWith(CredentialCipher.PREFIX)) {
            return false;
        }
        try {
            CredentialCipher.decryptIfPrefixed(value);
            return false;
        } catch (Exception e) {
            return true;
        }
    }

    /**
     * Names of the encrypted config rows whose stored value fails to decrypt.
     * A row that is blank or missing is unconfigured, not invalid.
     */
    public List<String> listInvalidEncryptedKeys() {
        List<String> invalid = new ArrayList<>();
        for (String name : ENCRYPTED_CONFIG_KEYS) {
            String raw = this.lambdaQuery()
                    .eq(SysConfig::getName, name)
                    .eq(SysConfig::getIsDeleted, false)
                    .last("limit 1")
                    .oneOpt()
                    .map(SysConfig::getValue)
                    .orElse(null);
            if (decryptFails(name, raw)) {
                invalid.add(name);
            }
        }
        return invalid;
    }

    private static String encryptValue(String name, String value) {
        return ENCRYPTED_CONFIG_KEYS.contains(name) ? CredentialCipher.encryptIfNeeded(value) : value;
    }

}
