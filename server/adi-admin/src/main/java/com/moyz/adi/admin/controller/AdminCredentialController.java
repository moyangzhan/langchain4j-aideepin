package com.moyz.adi.admin.controller;

import com.moyz.adi.common.security.credential.CredentialChangeMonitor;
import com.moyz.adi.common.security.credential.CredentialInvalidItem;
import com.moyz.adi.common.security.credential.CredentialReEncryptReq;
import com.moyz.adi.common.security.credential.CredentialReEncryptResult;
import com.moyz.adi.common.security.credential.CredentialReEncryptService;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import jakarta.annotation.Resource;
import org.springframework.validation.annotation.Validated;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

import java.util.List;

@Tag(name = "凭据管理 | Credential Management", description = "凭据管理 | Credential Management")
@RestController
@RequestMapping("/admin/credential")
@Validated
public class AdminCredentialController {

    @Resource
    private CredentialChangeMonitor credentialChangeMonitor;

    @Resource
    private CredentialReEncryptService credentialReEncryptService;

    @Operation(summary = "解密失败的凭据清单 | Credentials that fail to decrypt")
    @GetMapping("/invalid")
    public List<CredentialInvalidItem> invalid() {
        return credentialChangeMonitor.getDetectedItems();
    }

    @Operation(summary = "凭据重加密预检：按旧 Key 统计将刷新的范围 | Preview re-encryption scope")
    @PostMapping("/reencrypt/preview")
    public CredentialReEncryptResult preview(@Validated @RequestBody CredentialReEncryptReq req) {
        return credentialReEncryptService.preview(req.getOldKey());
    }

    @Operation(summary = "凭据重加密：按旧 Key 解密并按当前 Key 重写 | Re-encrypt credentials")
    @PostMapping("/reencrypt")
    public CredentialReEncryptResult reencrypt(@Validated @RequestBody CredentialReEncryptReq req) {
        return credentialReEncryptService.reencrypt(req.getOldKey());
    }
}

