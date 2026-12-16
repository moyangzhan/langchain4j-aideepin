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
     * Per-node warnings: the access control will refuse the node at run time,
     * or a copy cleared its inaccessible values. Each kind is returned by its own endpoint only.
     */
    private List<WfNodeWarning> warnings;

    /**
     * Whether the copy cleared the values the copier has no access to:
     * true when the copier is neither the creator of the source workflow nor an admin.
     * Returned by the copy endpoint only.
     */
    private Boolean inaccessibleValuesCleared;
    private LocalDateTime createTime;
    private LocalDateTime updateTime;
}
