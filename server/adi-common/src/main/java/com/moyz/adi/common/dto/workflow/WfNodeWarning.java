package com.moyz.adi.common.dto.workflow;

import lombok.Data;

@Data
public class WfNodeWarning {
    private String nodeUuid;
    private String nodeTitle;
    private String target;
    private String reason;
}
