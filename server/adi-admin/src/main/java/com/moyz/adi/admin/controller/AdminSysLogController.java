package com.moyz.adi.admin.controller;

import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.moyz.adi.common.dto.SysLogDto;
import com.moyz.adi.common.dto.SysLogSearchReq;
import com.moyz.adi.common.service.SysLogService;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import jakarta.annotation.Resource;
import jakarta.validation.constraints.Min;
import jakarta.validation.constraints.NotNull;
import org.springframework.validation.annotation.Validated;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

import java.util.List;

@Tag(name = "系统日志 | System Log", description = "系统日志 | System Log")
@RestController
@RequestMapping("/admin/sys-log")
@Validated
public class AdminSysLogController {

    @Resource
    private SysLogService sysLogService;

    @Operation(summary = "分页查询系统日志 | System log paginated search")
    @PostMapping("/search")
    public Page<SysLogDto> search(@RequestBody SysLogSearchReq req,
                                     @NotNull @Min(1) Integer currentPage,
                                     @NotNull @Min(10) Integer pageSize) {
        return sysLogService.search(req, currentPage, pageSize);
    }

    @Operation(summary = "系统日志场景列表 | System log scene options")
    @GetMapping("/scenes")
    public List<String> scenes() {
        return sysLogService.sceneKeys();
    }
}
