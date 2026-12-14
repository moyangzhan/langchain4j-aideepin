package com.moyz.adi.common.dto.workflow;

import lombok.Data;

import java.time.LocalDateTime;
import java.util.List;

@Data
public class WorkflowResp {
    private Long id;
    private String uuid;
    private String title;
    private String remark;
    private Boolean isPublic;
    private Long userId;
    private String userUuid;
    private String userName;
    private List<WfNodeDto> nodes;
    private List<WfEdgeReq> edges;

    /**
     * 需要提醒的节点：保存后运行时会被访问控制拒绝的节点，复制时敏感信息被清空的节点。各自只在对应的接口返回。
     * <p>
     * Nodes worth a warning: those the access control will refuse at run time, and those whose
     * sensitive values a copy cleared. Each kind is returned by its own endpoint only.
     * </p>
     */
    private List<WfNodeWarning> warnings;

    /**
     * 复制时敏感信息是否被清空：复制者不是源工作流的创建者、也不是管理员时为 true，仅复制接口返回。
     * <p>
     * Whether the copy cleared the sensitive values: true when the copier is neither the creator of
     * the source workflow nor an admin. Returned by the copy endpoint only.
     * </p>
     */
    private Boolean sensitiveValuesCleared;
    private LocalDateTime createTime;
    private LocalDateTime updateTime;
}
