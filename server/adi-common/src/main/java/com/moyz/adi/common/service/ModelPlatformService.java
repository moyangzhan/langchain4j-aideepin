package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.baomidou.mybatisplus.spring.service.impl.ServiceImpl;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.dto.ModelPlatformSearchReq;
import com.moyz.adi.common.entity.ModelPlatform;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.helper.LLMContext;
import com.moyz.adi.common.mapper.ModelPlatformMapper;
import com.moyz.adi.common.security.credential.CredentialChangeMonitor;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.util.MPPageUtil;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import org.springframework.beans.BeanUtils;
import org.springframework.stereotype.Service;

import java.util.List;

@Slf4j
@Service
public class ModelPlatformService extends ServiceImpl<ModelPlatformMapper, ModelPlatform> {
    public List<ModelPlatform> listAll() {
        List<ModelPlatform> platforms = this.lambdaQuery().eq(ModelPlatform::getIsDeleted, false).list();
        platforms.forEach(this::decryptApiKey);
        return platforms;
    }

    public Page<ModelPlatform> search(ModelPlatformSearchReq searchReq, Integer currentPage, Integer pageSize) {
        LambdaQueryWrapper<ModelPlatform> lambdaQueryWrapper = new LambdaQueryWrapper<>();
        lambdaQueryWrapper.like(StringUtils.isNotBlank(searchReq.getName()), ModelPlatform::getName, searchReq.getName());
        lambdaQueryWrapper.like(StringUtils.isNotBlank(searchReq.getTitle()), ModelPlatform::getTitle, searchReq.getTitle());
        lambdaQueryWrapper.eq(ModelPlatform::getIsDeleted, false);
        lambdaQueryWrapper.orderByDesc(ModelPlatform::getUpdateTime);
        Page<ModelPlatform> aiModelPage = baseMapper.selectPage(new Page<>(currentPage, pageSize), lambdaQueryWrapper);
        Page<ModelPlatform> result = MPPageUtil.convertToPage(aiModelPage, new Page<>(), ModelPlatform.class);
        result.getRecords().forEach(this::decryptApiKey);
        return result;
    }

    public ModelPlatform getByName(String name) {
        LambdaQueryWrapper<ModelPlatform> lambdaQueryWrapper = Wrappers.lambdaQuery();
        lambdaQueryWrapper
                .eq(ModelPlatform::getName, name)
                .eq(ModelPlatform::getIsDeleted, false);
        return decryptApiKey(baseMapper.selectOne(lambdaQueryWrapper));
    }

    public ModelPlatform getById(Long id) {
        LambdaQueryWrapper<ModelPlatform> lambdaQueryWrapper = Wrappers.lambdaQuery();
        lambdaQueryWrapper
                .eq(ModelPlatform::getId, id)
                .eq(ModelPlatform::getIsDeleted, false);
        return decryptApiKey(baseMapper.selectOne(lambdaQueryWrapper));
    }

    public ModelPlatform addOne(ModelPlatform modelPlatform) {
        if (!ThreadContext.getCurrentUser().getIsAdmin()) {
            throw new BaseException(ErrorEnum.A_USER_NOT_AUTH);
        }
        ModelPlatform exist = this.getByName(modelPlatform.getName());
        if (null != exist) {
            throw new IllegalArgumentException("Model platform with name " + modelPlatform.getName() + " already exists.");
        }
        ModelPlatform newObj = new ModelPlatform();
        BeanUtils.copyProperties(modelPlatform, newObj);
        newObj.setId(null);
        newObj.setCreateTime(null);
        newObj.setUpdateTime(null);
        newObj.setIsDeleted(null);
        modelPlatform.setApiKey(CredentialCipher.encryptIfNeeded(modelPlatform.getApiKey()));
        this.save(modelPlatform);
        return this.getByName(modelPlatform.getName());
    }

    public ModelPlatform edit(ModelPlatform modelPlatform) {
        if (!ThreadContext.getCurrentUser().getIsAdmin()) {
            throw new BaseException(ErrorEnum.A_USER_NOT_AUTH);
        }
        ModelPlatform exist = this.getById(modelPlatform.getId());
        if (null == exist) {
            throw new IllegalArgumentException("Model platform with id " + modelPlatform.getId() + " does not exist.");
        }
        if (Boolean.TRUE.equals(exist.getCredentialDecryptFailed())
                && StringUtils.isBlank(modelPlatform.getApiKey())) {
            throw new BaseException(ErrorEnum.A_CREDENTIAL_DECRYPT_FAILED_REFILL);
        }
        exist.setCreateTime(null);
        exist.setUpdateTime(null);
        BeanUtils.copyProperties(modelPlatform, exist);
        exist.setApiKey(CredentialCipher.encryptIfNeeded(modelPlatform.getApiKey()));
        this.updateById(exist);
        ModelPlatform newPlatform = this.getById(modelPlatform.getId());

        //Update all related LLMService platform info
        LLMContext.getAllServices().forEach(service -> {
            if (service.getPlatform().getName().equals(newPlatform.getName())) {
                service.setPlatform(newPlatform);
            }
        });
        return newPlatform;
    }

    public ModelPlatform getByIdOrThrow(Long id) {
        ModelPlatform exist = baseMapper.selectById(id);
        if (null == exist) {
            throw new BaseException(ErrorEnum.A_MODEL_NOT_FOUND);
        }
        return decryptApiKey(exist);
    }

    public void softDelete(Long id) {
        if (!ThreadContext.getCurrentUser().getIsAdmin()) {
            throw new BaseException(ErrorEnum.A_USER_NOT_AUTH);
        }
        ModelPlatform updateObj = new ModelPlatform();
        updateObj.setId(id);
        updateObj.setIsDeleted(true);
        baseMapper.updateById(updateObj);
    }

    private ModelPlatform decryptApiKey(ModelPlatform platform) {
        if (null != platform) {
            String stored = platform.getApiKey();
            if (StringUtils.isNotBlank(stored) && stored.startsWith(CredentialCipher.PREFIX)) {
                try {
                    platform.setApiKey(CredentialCipher.decryptIfPrefixed(stored));
                } catch (Exception e) {
                    log.error("Model platform {} API key failed to decrypt, set blank until it is refilled "
                            + "or re-encrypted, the AES key may have been changed", platform.getName(), e);
                    CredentialChangeMonitor.notifyDecryptFailure();
                    platform.setApiKey(null);
                    platform.setCredentialDecryptFailed(true);
                }
            }
        }
        return platform;
    }
}
