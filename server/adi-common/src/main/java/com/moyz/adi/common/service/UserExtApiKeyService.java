package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.spring.service.impl.ServiceImpl;
import com.moyz.adi.common.entity.UserExtApiKey;
import com.moyz.adi.common.mapper.UserExtApiKeyMapper;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;

import java.util.List;

@Slf4j
@Service
public class UserExtApiKeyService extends ServiceImpl<UserExtApiKeyMapper, UserExtApiKey> {

    /**
     * 根据用户ID和资源类型获取API Key记录
     */
    public UserExtApiKey getByUserAndType(Long userId, String resourceType) {
        return this.lambdaQuery()
                .eq(UserExtApiKey::getUserId, userId)
                .eq(UserExtApiKey::getResourceType, resourceType)
                .eq(UserExtApiKey::getIsDeleted, false)
                .one();
    }

    /**
     * Lists the candidates of a resource type whose stored key hash matches;
     * callers confirm the full key against every candidate.
     */
    public List<UserExtApiKey> getByApiKeyHash(String resourceType, String apiKeyHash) {
        return this.lambdaQuery()
                .eq(UserExtApiKey::getResourceType, resourceType)
                .eq(UserExtApiKey::getApiKeyHash, apiKeyHash)
                .eq(UserExtApiKey::getIsDeleted, false)
                .list();
    }

    /**
     * 新增或更新用户的API Key
     */
    public void saveOrUpdate(Long userId, String resourceType, String encryptedKey, String apiKeyHash) {
        UserExtApiKey existing = getByUserAndType(userId, resourceType);

        if (existing != null) {
            this.lambdaUpdate()
                    .eq(UserExtApiKey::getId, existing.getId())
                    .set(UserExtApiKey::getApiKey, encryptedKey)
                    .set(UserExtApiKey::getApiKeyHash, apiKeyHash)
                    .update();
        } else {
            UserExtApiKey newRecord = new UserExtApiKey();
            newRecord.setUserId(userId);
            newRecord.setResourceType(resourceType);
            newRecord.setApiKey(encryptedKey);
            newRecord.setApiKeyHash(apiKeyHash);
            this.save(newRecord);
        }
    }
}
