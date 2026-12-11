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
     * 保存后运行时会被访问控制拒绝的节点，仅保存接口返回。
     * <p>
     * Nodes that the access control will refuse at run time, returned by the save endpoint only.
     * </p>
     */
    private List<WfNodeWarning> warnings;
    private LocalDateTime createTime;
    private LocalDateTime updateTime;
}
