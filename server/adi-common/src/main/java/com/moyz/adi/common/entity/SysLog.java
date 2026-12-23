package com.moyz.adi.common.entity;

import com.baomidou.mybatisplus.annotation.TableField;
import com.baomidou.mybatisplus.annotation.TableName;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;

@Data
@EqualsAndHashCode(callSuper = true)
@TableName(value = "adi_sys_log", autoResultMap = true)
@Schema(title = "System Log")
public class SysLog extends BaseEntity {

    @Schema(title = "Operator")
    @TableField("user_id")
    private Long userId;

    @Schema(title = "Scene key, e.g. credential_reencrypt, sys_config:storage_location_ali_oss or system_startup")
    @TableField("scene")
    private String scene;

    @Schema(title = "Stored value before the change (empty when not applicable)")
    @TableField("before_value")
    private String beforeValue;

    @Schema(title = "Stored value after the change (empty when not applicable)")
    @TableField("after_value")
    private String afterValue;

    @Schema(title = "Remark")
    @TableField("remark")
    private String remark;

    @Schema(title = "Operation duration in ms")
    @TableField("duration")
    private Integer duration;
}
