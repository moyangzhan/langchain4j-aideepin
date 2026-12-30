package com.moyz.adi.common.config;

import com.moyz.adi.common.cosntant.RedisKeyConstant;
import com.moyz.adi.common.service.SysConfigService;
import com.moyz.adi.common.util.LocalCache;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.data.redis.connection.DefaultMessage;
import org.springframework.data.redis.connection.Message;
import org.springframework.data.redis.connection.MessageListener;
import org.springframework.data.redis.connection.RedisConnectionFactory;
import org.springframework.data.redis.listener.ChannelTopic;
import org.springframework.data.redis.listener.RedisMessageListenerContainer;
import org.springframework.test.util.ReflectionTestUtils;

import java.nio.charset.StandardCharsets;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;

/**
 * The listener refreshes the changed key only for messages published by other instances,
 * tolerates malformed bodies and swallowed refresh failures, and the container
 * subscribes the config:changed channel on the auto-configured connection factory.
 */
class SysConfigChangePubSubConfigTest {

    private static final String INSTANCE_UUID = "019a0000000000000000000000000000";

    private SysConfigChangePubSubConfig config;
    private SysConfigService sysConfigService;

    @BeforeEach
    void setUp() {
        config = new SysConfigChangePubSubConfig();
        sysConfigService = mock(SysConfigService.class);
        ReflectionTestUtils.setField(config, "sysConfigService", sysConfigService);
    }

    @AfterEach
    void tearDown() {
        LocalCache.INSTANCE_UUID = null;
    }

    @Test
    void skipsTheMessagePublishedByThisInstance() {
        LocalCache.INSTANCE_UUID = INSTANCE_UUID;

        config.onSysConfigChanged(message("config:default_locale|" + INSTANCE_UUID), new byte[0]);

        verifyNoInteractions(sysConfigService);
    }

    @Test
    void refreshesTheKeyForAMessageFromAnotherInstance() {
        config.onSysConfigChanged(message("config:default_locale|another-instance"), new byte[0]);

        verify(sysConfigService).refreshCachedKey("default_locale");
    }

    @Test
    void ignoresMalformedMessages() {
        config.onSysConfigChanged(message("default_locale|another-instance"), new byte[0]);
        config.onSysConfigChanged(message("config:default_locale"), new byte[0]);
        config.onSysConfigChanged(message("config:|another-instance"), new byte[0]);

        verifyNoInteractions(sysConfigService);
    }

    @Test
    void swallowsARefreshFailure() {
        doThrow(new RuntimeException("refresh failed")).when(sysConfigService).refreshCachedKey("default_locale");

        assertDoesNotThrow(
                () -> config.onSysConfigChanged(message("config:default_locale|another-instance"), new byte[0]));
    }

    @Test
    void subscribesTheSysConfigChannelOnTheContainer() {
        RedisMessageListenerContainer container = spy(new RedisMessageListenerContainer());

        config.subscribeSysConfigChange(container);

        ArgumentCaptor<MessageListener> listenerCaptor = ArgumentCaptor.forClass(MessageListener.class);
        ArgumentCaptor<ChannelTopic> topicCaptor = ArgumentCaptor.forClass(ChannelTopic.class);
        verify(container).addMessageListener(listenerCaptor.capture(), topicCaptor.capture());
        assertEquals(RedisKeyConstant.SYS_CONFIG_CHANGED_CHANNEL, topicCaptor.getValue().getTopic());

        listenerCaptor.getValue().onMessage(message("config:default_locale|another-instance"), new byte[0]);
        verify(sysConfigService).refreshCachedKey("default_locale");
    }

    @Test
    void bindsTheAutoConfiguredConnectionFactory() {
        RedisConnectionFactory connectionFactory = mock(RedisConnectionFactory.class);

        RedisMessageListenerContainer container = config.redisMessageListenerContainer(connectionFactory);

        assertSame(connectionFactory, container.getConnectionFactory());
    }

    private Message message(String body) {
        return new DefaultMessage(
                RedisKeyConstant.SYS_CONFIG_CHANGED_CHANNEL.getBytes(StandardCharsets.UTF_8),
                body.getBytes(StandardCharsets.UTF_8));
    }
}
