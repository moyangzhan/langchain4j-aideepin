package com.moyz.adi.common.config;

import com.moyz.adi.common.cosntant.RedisKeyConstant;
import com.moyz.adi.common.service.SysConfigService;
import com.moyz.adi.common.util.LocalCache;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.data.redis.connection.Message;
import org.springframework.data.redis.connection.RedisConnectionFactory;
import org.springframework.data.redis.listener.ChannelTopic;
import org.springframework.data.redis.listener.RedisMessageListenerContainer;

import java.nio.charset.StandardCharsets;

/**
 * Redis pub/sub wiring that carries sys-config change notifications across instances.
 */
@Slf4j
@Configuration
public class SysConfigChangePubSubConfig {

    private static final String MESSAGE_PREFIX = "config:";

    private static final String MESSAGE_SEPARATOR = "|";

    @Resource
    private SysConfigService sysConfigService;

    @Bean
    public RedisMessageListenerContainer redisMessageListenerContainer(RedisConnectionFactory connectionFactory) {
        RedisMessageListenerContainer container = new RedisMessageListenerContainer();
        container.setConnectionFactory(connectionFactory);
        subscribeSysConfigChange(container);
        return container;
    }

    void subscribeSysConfigChange(RedisMessageListenerContainer container) {
        container.addMessageListener(this::onSysConfigChanged,
                new ChannelTopic(RedisKeyConstant.SYS_CONFIG_CHANGED_CHANNEL));
    }

    void onSysConfigChanged(Message message, byte[] pattern) {
        try {
            String body = new String(message.getBody(), StandardCharsets.UTF_8);
            ChangeMessage change = parseMessage(body);
            if (null == change) {
                log.warn("Ignored a malformed sys-config change message: {}", body);
                return;
            }
            if (change.instanceUuid().equals(LocalCache.INSTANCE_UUID)) {
                return;
            }
            sysConfigService.refreshCachedKey(change.key());
            log.info("Applied the sys-config change of {} from instance {}", change.key(), change.instanceUuid());
        } catch (Exception e) {
            log.warn("Failed to handle the sys-config change message", e);
        }
    }

    /**
     * Builds the message body published on the change channel: config:<key>|<instanceUuid>.
     */
    public static String buildMessage(String key, String instanceUuid) {
        return MESSAGE_PREFIX + key + MESSAGE_SEPARATOR + instanceUuid;
    }

    /**
     * Parses a message body into the changed key and the origin instance uuid.
     * Returns null when the body is malformed.
     */
    private static ChangeMessage parseMessage(String body) {
        if (!body.startsWith(MESSAGE_PREFIX)) {
            return null;
        }
        int separator = body.lastIndexOf(MESSAGE_SEPARATOR);
        if (separator < MESSAGE_PREFIX.length()) {
            return null;
        }
        String key = body.substring(MESSAGE_PREFIX.length(), separator);
        String instanceUuid = body.substring(separator + MESSAGE_SEPARATOR.length());
        if (key.isBlank() || instanceUuid.isBlank()) {
            return null;
        }
        return new ChangeMessage(key, instanceUuid);
    }

    private record ChangeMessage(String key, String instanceUuid) {
    }
}
