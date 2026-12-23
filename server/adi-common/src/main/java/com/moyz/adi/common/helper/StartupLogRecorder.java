package com.moyz.adi.common.helper;

import com.moyz.adi.common.service.SysLogService;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.springframework.boot.context.event.ApplicationReadyEvent;
import org.springframework.context.event.EventListener;
import org.springframework.stereotype.Component;

import java.net.InetAddress;
import java.net.NetworkInterface;
import java.time.Duration;
import java.util.Enumeration;

/**
 * Writes one system_startup row per application instance once the application is ready.
 * The row carries the instance ip in remark and the startup duration in the duration column,
 * so multiple instances on the same host can be told apart.
 * Failures are logged and swallowed; startup logging must never fail the boot.
 */
@Slf4j
@Component
public class StartupLogRecorder {

    @Resource
    private SysLogService sysLogService;

    @EventListener(ApplicationReadyEvent.class)
    public void onApplicationReady(ApplicationReadyEvent event) {
        Duration timeTaken = event.getTimeTaken();
        record(null == timeTaken ? 0 : timeTaken.toMillis());
    }

    void record(long startupMillis) {
        String remark = "ip=" + resolveInstanceIp();
        sysLogService.recordStartup(remark, (int) startupMillis);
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
            log.warn("Failed to resolve the instance ip for the startup log", e);
        }
        return "127.0.0.1";
    }
}
