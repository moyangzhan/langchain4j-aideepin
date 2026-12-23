package com.moyz.adi.common.file;

import com.aliyun.oss.OSS;
import com.aliyun.oss.OSSClientBuilder;
import com.aliyun.oss.model.DeleteObjectsRequest;
import com.aliyun.oss.model.DeleteObjectsResult;
import com.aliyun.oss.model.PutObjectResult;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.JsonUtil;
import com.moyz.adi.common.util.LocalCache;
import com.moyz.adi.common.vo.AliOssConfig;
import lombok.Getter;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.math.NumberUtils;
import org.springframework.stereotype.Service;

import java.io.ByteArrayInputStream;
import java.io.InputStream;
import java.util.List;

import static com.moyz.adi.common.cosntant.AdiConstant.STORAGE_LOCATION_VALUE_ALI_OSS;

@Slf4j
@Service
public class AliyunOssFileHelper {

    private OSS client = null;
    @Getter
    private AliOssConfig configObj = null;
    private String configStr = "";

    public synchronized void init() {
        String aliStorageConfigKey = AdiConstant.SysConfigKey.STORAGE_LOCATION_ALI_OSS;
        String newConfigStr = LocalCache.CONFIGS.get(aliStorageConfigKey);
        if (StringUtils.isBlank(newConfigStr)) {
            if (null == client) {
                logOssUnavailable("Aliyun OSS config is missing or blank, skip initializing OSSClient");
            } else {
                log.warn("Aliyun OSS config is missing or blank, keeping the previously initialized client");
            }
            return;
        }
        //配置没有变化，无需重新加载
        // Config unchanged, no need to reload
        if (configStr.equals(newConfigStr)) {
            return;
        }
        //配置有变化，重新加载
        // Config changed, reload
        AliOssConfig newConfigObj = JsonUtil.fromJson(newConfigStr, AliOssConfig.class);
        if (null == newConfigObj) {
            throw new BaseException(ErrorEnum.C_ALI_OSS_CONFIG_ERROR, "Aliyun OSS config error: invalid config value for key " + aliStorageConfigKey);
        }
        if (null != client) {
            client.shutdown();
            client = null;
        }
        if (StringUtils.isAnyBlank(newConfigObj.getEndpoint(), newConfigObj.getAccessKeyId(), newConfigObj.getAccessKeySecret(), newConfigObj.getBucketName())) {
            logOssUnavailable("Aliyun OSS config is incomplete, skip initializing OSSClient");
            return;
        }
        configStr = newConfigStr;
        configObj = newConfigObj;
        client = new OSSClientBuilder().build(configObj.getEndpoint(), configObj.getAccessKeyId(), configObj.getAccessKeySecret());
    }

    /**
     * Logs a startup message for a skipped OSS client: an ERROR asking the administrator to fix
     * the config or switch storage back to local when OSS is the active storage location,
     * otherwise a benign INFO.
     */
    private void logOssUnavailable(String message) {
        if (STORAGE_LOCATION_VALUE_ALI_OSS == NumberUtils.toInt(LocalCache.CONFIGS.get(AdiConstant.SysConfigKey.STORAGE_LOCATION))) {
            log.error("{}; Aliyun OSS is the active storage location and is unavailable, fix the OSS config or switch storage location to local", message);
        } else {
            log.info(message);
        }
    }

    public void reload() {
        init();
    }

    /**
     * Whether the OSS client is initialized from a complete config.
     */
    public boolean isAvailable() {
        return null != client && null != configObj;
    }

    public void saveObj(byte[] bytes, String name) {
        checkClientAvailable();
        InputStream is = new ByteArrayInputStream(bytes);
        try {
            PutObjectResult putObjectResult = client.putObject(configObj.getBucketName(), name, is);
            if (null != putObjectResult) {
                log.info("Ali oss put object:{}", putObjectResult.getETag());
            }
        } catch (RuntimeException e) {
            log.error("Aliyun OSS put object failed, name:{}", name, e);
            throw new BaseException(ErrorEnum.C_OSS_UNAVAILABLE);
        }
    }

    public void deleteObjs(List<String> objectNames) {
        checkClientAvailable();
        try {
            DeleteObjectsResult deleteObjectsResult = client.deleteObjects(new DeleteObjectsRequest(configObj.getBucketName()).withKeys(objectNames));
            List<String> deletedObjects = deleteObjectsResult.getDeletedObjects();
            for (String object : deletedObjects) {
                log.warn("Object {} deleted", object);
            }
        } catch (RuntimeException e) {
            log.error("Aliyun OSS delete objects failed", e);
            throw new BaseException(ErrorEnum.C_OSS_UNAVAILABLE);
        }
    }

    public boolean doesObjectExist(String objectName) {
        checkClientAvailable();
        try {
            return client.doesObjectExist(configObj.getBucketName(), objectName);
        } catch (RuntimeException e) {
            log.error("Aliyun OSS object existence check failed, name:{}", objectName, e);
            throw new BaseException(ErrorEnum.C_OSS_UNAVAILABLE);
        }
    }

    /**
     * 获取完整访问路径 | Get the full access URL
     *
     * @param objectName 对象名称 | Object name
     * @return 完整访问路径 | Full access URL
     */
    public String getUrl(String objectName) {
        checkClientAvailable();
        return "https://" + configObj.getBucketName() + "." + configObj.getEndpoint() + "/" + objectName;
    }

    private void checkClientAvailable() {
        if (null == client || null == configObj) {
            throw new BaseException(ErrorEnum.C_OSS_UNAVAILABLE);
        }
    }
}
