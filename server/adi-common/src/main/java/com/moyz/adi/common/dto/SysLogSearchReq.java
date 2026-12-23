package com.moyz.adi.common.dto;

import lombok.Data;

@Data
public class SysLogSearchReq {

    private String scene;

    private String userName;

    private Long[] createTime;
}
