package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.baomidou.mybatisplus.extension.toolkit.ChainWrappers;
import com.baomidou.mybatisplus.spring.service.impl.ServiceImpl;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.dto.mcp.McpAddOrEditReq;
import com.moyz.adi.common.dto.mcp.McpCommonParam;
import com.moyz.adi.common.dto.mcp.McpSearchReq;
import com.moyz.adi.common.entity.Mcp;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.McpMapper;
import com.moyz.adi.common.security.credential.CredentialChangeMonitor;
import com.moyz.adi.common.util.AesUtil;
import com.moyz.adi.common.util.McpHttpParameters;
import com.moyz.adi.common.util.PrivilegeUtil;
import com.moyz.adi.common.util.UuidUtil;
import org.apache.commons.lang3.StringUtils;
import org.springframework.beans.BeanUtils;
import org.springframework.stereotype.Service;

import java.util.List;

import static com.moyz.adi.common.enums.ErrorEnum.A_MCP_SERVER_NOT_FOUND;

/**
 * MCP servers are maintained by system administrators only.
 */
@Service
public class McpService extends ServiceImpl<McpMapper, Mcp> {

    public Mcp addOrUpdate(McpAddOrEditReq addOrEditReq, boolean decryptEnv) {
        Mcp result;
        if (StringUtils.isBlank(addOrEditReq.getUuid())) {
            Mcp mcp = new Mcp();
            BeanUtils.copyProperties(addOrEditReq, mcp);
            mcp.setUuid(UuidUtil.createShort());
            validateHttpBindings(mcp);
            encryptEnv(mcp.getPresetParams());
            this.save(mcp);
            result = mcp;
        } else {
            Mcp mcp = PrivilegeUtil.checkAndGetByUuid(addOrEditReq.getUuid(), this.query(), A_MCP_SERVER_NOT_FOUND);
            Mcp updateObj = new Mcp();
            BeanUtils.copyProperties(addOrEditReq, updateObj, "id", "uuid");
            validateHttpBindings(updateObj);
            encryptEnv(updateObj.getPresetParams());
            updateObj.setId(mcp.getId());
            this.updateById(updateObj);
            result = updateObj;
        }
        return decryptEnv(result, decryptEnv);
    }

    public Page<Mcp> search(McpSearchReq req, Integer currentPage, Integer pageSize, boolean decryptEnv) {
        Page<Mcp> page = this.lambdaQuery()
                .like(StringUtils.isNotBlank(req.getTitle()), Mcp::getTitle, req.getTitle())
                .eq(StringUtils.isNotBlank(req.getInstallType()), Mcp::getInstallType, req.getInstallType())
                .eq(StringUtils.isNotBlank(req.getTransportType()), Mcp::getTransportType, req.getTransportType())
                .eq(null != req.getIsEnable(), Mcp::getIsEnable, req.getIsEnable())
                .orderByDesc(Mcp::getUpdateTime)
                .page(new Page<>(currentPage, pageSize));
        page.setRecords(page.getRecords().stream().map(mcp -> decryptEnv(mcp, decryptEnv)).toList());
        return page;
    }

    public List<Mcp> listByIds(List<Long> ids, boolean decryptEnv) {
        List<Mcp> list = this.lambdaQuery()
                .in(Mcp::getId, ids)
                .eq(Mcp::getIsDeleted, false)
                .list();
        return list.stream().map(mcp -> decryptEnv(mcp, decryptEnv)).toList();
    }

    /**
     * Search for the public listing: returns enabled, non-deleted entries only,
     * regardless of what the request carries.
     */
    public Page<Mcp> searchPublic(McpSearchReq req, Integer currentPage, Integer pageSize, boolean decryptEnv) {
        Page<Mcp> page = this.lambdaQuery()
                .like(StringUtils.isNotBlank(req.getTitle()), Mcp::getTitle, req.getTitle())
                .eq(StringUtils.isNotBlank(req.getInstallType()), Mcp::getInstallType, req.getInstallType())
                .eq(StringUtils.isNotBlank(req.getTransportType()), Mcp::getTransportType, req.getTransportType())
                .eq(Mcp::getIsEnable, true)
                .eq(Mcp::getIsDeleted, false)
                .orderByDesc(Mcp::getUpdateTime)
                .page(new Page<>(currentPage, pageSize));
        page.setRecords(page.getRecords().stream().map(mcp -> decryptEnv(mcp, decryptEnv)).toList());
        return page;
    }

    /**
     * Lookup by ids for the public listing: returns enabled, non-deleted entries only.
     */
    public List<Mcp> listPublicByIds(List<Long> ids, boolean decryptEnv) {
        List<Mcp> list = this.lambdaQuery()
                .in(Mcp::getId, ids)
                .eq(Mcp::getIsDeleted, false)
                .eq(Mcp::getIsEnable, true)
                .list();
        return list.stream().map(mcp -> decryptEnv(mcp, decryptEnv)).toList();
    }

    /**
     * 获取系统中所有已启用的 MCP 服务列表
     */
    public List<Mcp> listAllEnabled() {
        return this.lambdaQuery()
                .eq(Mcp::getIsEnable, true)
                .eq(Mcp::getIsDeleted, false)
                .orderByDesc(Mcp::getUpdateTime)
                .list();
    }

    public int enable(String uuid, Boolean isEnable) {
        Mcp existObj = PrivilegeUtil.checkAndGetByUuid(uuid, this.query(), A_MCP_SERVER_NOT_FOUND);
        Mcp updateObj = new Mcp();
        updateObj.setId(existObj.getId());
        updateObj.setIsEnable(isEnable);
        return baseMapper.updateById(updateObj);
    }

    public void softDelete(String uuid) {
        PrivilegeUtil.checkAndDelete(uuid, this.query(), this.update(), A_MCP_SERVER_NOT_FOUND);
    }

    public Mcp getOrThrow(Long id, boolean decryptEnv) {
        Mcp mcp = ChainWrappers.lambdaQueryChain(baseMapper).eq(Mcp::getId, id)
                .eq(Mcp::getIsDeleted, false)
                .oneOpt()
                .orElseThrow(() -> new BaseException(A_MCP_SERVER_NOT_FOUND));
        return decryptEnv(mcp, decryptEnv);
    }

    private void encryptEnv(List<McpCommonParam> env) {
        if (env != null && !env.isEmpty()) {
            for (McpCommonParam e : env) {
                if (Boolean.TRUE.equals(e.getRequireEncrypt()) && e.getValue() != null) {
                    e.setValue(AesUtil.encrypt(String.valueOf(e.getValue())));
                    e.setEncrypted(true);
                }
            }
        }
    }

    /**
     * Returns a detached copy of the MCP entry with its presetParams values transformed.
     *
     * @param stored     the stored MCP entry
     * @param decryptEnv true decrypts encrypted values, false masks every value as ***
     * @return the copy with the transformed values
     */
    private Mcp decryptEnv(Mcp stored, boolean decryptEnv) {
        Mcp mcp = new Mcp();
        BeanUtils.copyProperties(stored, mcp);
        if (stored.getPresetParams() != null) {
            mcp.setPresetParams(stored.getPresetParams().stream().map(param -> {
                McpCommonParam copy = new McpCommonParam();
                BeanUtils.copyProperties(param, copy);
                return copy;
            }).toList());
        }
        if (mcp.getPresetParams() != null && !mcp.getPresetParams().isEmpty()) {
            for (McpCommonParam e : mcp.getPresetParams()) {
                if (decryptEnv) {
                    if (Boolean.TRUE.equals(e.getEncrypted()) && e.getValue() != null) {
                        try {
                            e.setValue(AesUtil.decrypt(String.valueOf(e.getValue())));
                        } catch (RuntimeException ex) {
                            CredentialChangeMonitor.notifyDecryptFailure();
                            throw ex;
                        }
                        e.setEncrypted(false);
                    }
                } else {
                    e.setValue("***");
                }
            }
        }
        return mcp;
    }

    private void validateHttpBindings(Mcp mcp) {
        if (AdiConstant.McpConstant.TRANSPORT_TYPE_SSE.equals(mcp.getTransportType())
                || AdiConstant.McpConstant.TRANSPORT_TYPE_STREAMABLE_HTTP.equals(mcp.getTransportType())) {
            McpHttpParameters.validate(mcp);
        }
    }
}
