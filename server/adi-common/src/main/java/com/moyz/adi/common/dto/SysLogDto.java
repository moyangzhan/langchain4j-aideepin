package com.moyz.adi.common.dto;

import lombok.Data;

import java.time.LocalDateTime;

@Data
public class SysLogDto {

    private Long id;

    private Long userId;

    private String userName;

    private String scene;

    private String beforeValue;

    private String afterValue;

    private String remark;

    private Integer duration;

    private LocalDateTime createTime;
}
