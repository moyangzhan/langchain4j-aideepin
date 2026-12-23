package com.moyz.adi.common.entity;

import com.baomidou.mybatisplus.annotation.TableField;
import com.baomidou.mybatisplus.annotation.TableName;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;

import java.io.Serial;

@Data
@EqualsAndHashCode(callSuper = true)
@TableName("adi_workflow")
@Schema(title = "工作流定义 | workflow definition")
public class Workflow extends BaseEntity {

    @Serial
    private static final long serialVersionUID = 1L;

    @TableField("uuid")
    private String uuid;

    @TableField("title")
    private String title;

    @TableField("remark")
    private String remark;

    @TableField("user_id")
    private Long userId;

    @TableField("is_public")
    private Boolean isPublic;

    @TableField("is_enable")
    private Boolean isEnable;

    @TableField("api_key")
    private String apiKey;

    @Schema(title = "API Key 的 SHA-256 哈希（定长匹配用，不可逆） | SHA-256 hash of the API key for exact-match lookup")
    @TableField("api_key_hash")
    private String apiKeyHash;
}
