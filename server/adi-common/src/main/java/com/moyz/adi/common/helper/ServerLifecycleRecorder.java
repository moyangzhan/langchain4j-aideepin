package com.moyz.adi.common.helper;

import com.moyz.adi.common.service.SysLogService;
import com.moyz.adi.common.util.LocalCache;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.boot.context.event.ApplicationReadyEvent;
import org.springframework.context.event.ContextClosedEvent;
import org.springframework.context.event.EventListener;
import org.springframework.stereotype.Component;

import java.net.InetAddress;
import java.net.NetworkInterface;
import java.time.Duration;
import java.util.Enumeration;

/**
 * Writes the server_startup and server_shutdown rows for this application instance:
 * one row when the application is ready, one when the context closes.
 * The remark carries the instance ip, port and uuid.
 * The duration column carries the startup duration.
 * Multiple instances on the same host can be told apart.
 * Failures are logged and swallowed; lifecycle logging must never fail the boot or the shutdown.
 */
@Slf4j
@Component
public class ServerLifecycleRecorder {

    @Resource
    private SysLogService sysLogService;

    @Value("${server.port:8080}")
    private int port;

    @EventListener(ApplicationReadyEvent.class)
    public void onApplicationReady(ApplicationReadyEvent event) {
        Duration timeTaken = event.getTimeTaken();
        recordStartup(null == timeTaken ? 0 : timeTaken.toMillis());
    }

    @EventListener(ContextClosedEvent.class)
    public void onContextClosed(ContextClosedEvent event) {
        recordShutdown();
    }

    void recordStartup(long startupMillis) {
        sysLogService.recordStartup(instanceRemark(), (int) startupMillis);
    }

    void recordShutdown() {
        sysLogService.recordShutdown(instanceRemark());
    }

    /**
     * Builds the remark shared by the startup and shutdown rows.
     * Format: ip=<ip>;port=<port>;instance=<uuid>.
     */
    String instanceRemark() {
        return "ip=" + resolveInstanceIp() + ";port=" + port + ";instance=" + LocalCache.INSTANCE_UUID;
    }

    /**
     * Returns a local non-loopback address of this instance; falls back to 127.0.0.1
     * when no usable network interface exists or resolution fails.
     */
    String resolveInstanceIp() {
        try {
            Enumeration<NetworkInterface> interfaces = NetworkInterface.getNetworkInterfaces();
            while (null != interfaces && interfaces.hasMoreElements()) {
                NetworkInterface networkInterface = interfaces.nextElement();
                if (!networkInterface.isUp() || networkInterface.isLoopback()) {
                    continue;
                }
                Enumeration<InetAddress> addresses = networkInterface.getInetAddresses();
                while (addresses.hasMoreElements()) {
                    InetAddress address = addresses.nextElement();
                    if (address.isLoopbackAddress() || address.isLinkLocalAddress()) {
                        continue;
                    }
                    return address.getHostAddress();
                }
            }
        } catch (Exception e) {
            log.warn("Failed to resolve the instance ip for the lifecycle log", e);
        }
        return "127.0.0.1";
    }
}
