package com.moyz.adi.chat.controller;

import com.moyz.adi.common.config.AdiProperties;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.dto.LoginReq;
import com.moyz.adi.common.dto.LoginResp;
import com.moyz.adi.common.dto.PasswordResetPreviewResp;
import com.moyz.adi.common.dto.RegisterReq;
import com.moyz.adi.common.searchengine.SearchEngineServiceContext;
import com.moyz.adi.common.service.UserService;
import com.moyz.adi.common.util.SpringUtil;
import com.moyz.adi.common.vo.SearchEngineInfo;
import com.ramostear.captcha.HappyCaptcha;
import com.ramostear.captcha.support.CaptchaType;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.Parameter;
import io.swagger.v3.oas.annotations.tags.Tag;
import jakarta.annotation.Resource;
import jakarta.servlet.http.Cookie;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.validation.constraints.NotBlank;
import lombok.extern.slf4j.Slf4j;
import org.hibernate.validator.constraints.Length;
import org.springframework.http.MediaType;
import org.springframework.validation.annotation.Validated;
import org.springframework.web.bind.annotation.*;

import java.io.IOException;
import java.net.URLEncoder;
import java.nio.charset.StandardCharsets;
import java.util.List;

import static org.springframework.http.HttpHeaders.AUTHORIZATION;


@Slf4j
@Tag(name = "权限controller | Auth Controller", description = "权限controller | Auth Controller")
@RestController
@RequestMapping("auth")
public class AuthController {

    @Resource
    private AdiProperties adiProperties;

    @Resource
    private UserService userService;

    @Operation(summary = "注册 | Register")
    @PostMapping(value = "/register", produces = MediaType.TEXT_PLAIN_VALUE)
    public String register(@Validated @RequestBody RegisterReq registerReq) {
        return SpringUtil.getMessage(userService.register(registerReq.getEmail(), registerReq.getPassword(), registerReq.getCaptchaId(), registerReq.getCaptchaCode()));
    }

    /**
     * 图形验证码位数必须显式指定：HappyCaptcha 默认 5 位，与 RegisterReq 固定的 4 位校验对不上会永远失败
     * <p>
     * The captcha length must be set explicitly: HappyCaptcha defaults to 5, which would never match the 4-character check in RegisterReq
     */
    @Operation(summary = "注册的验证码 | Registration Captcha")
    @GetMapping("/register/captcha")
    public void registerCaptcha(@Parameter(description = "验证码ID | Captcha ID") @RequestParam @Length(min = 32) String captchaId,
                                HttpServletRequest request,
                                HttpServletResponse response) {
        HappyCaptcha happyCaptcha = HappyCaptcha.require(request, response)
                .type(CaptchaType.WORD_NUMBER_UPPER).length(AdiConstant.AUTH_CAPTCHA_LENGTH).build().finish();
        String captchaCode = happyCaptcha.getCode();
        userService.cacheRegisterCaptcha(captchaId, captchaCode);
        happyCaptcha.output();
    }

    @Operation(summary = "激活链接兼容（旧邮件链接，重定向到前端激活页）| Legacy activation link, redirects to the frontend activation page")
    @GetMapping("active")
    public void activeCompat(@RequestParam("code") String activeCode, HttpServletResponse response) throws IOException {
        response.sendRedirect(adiProperties.getFrontendUrl() + "/#/active?code=" + URLEncoder.encode(activeCode, StandardCharsets.UTF_8));
    }

    @Operation(summary = "激活 | Activate")
    @PostMapping("active")
    public boolean active(@RequestParam("code") String activeCode) {
        userService.active(activeCode);
        return true;
    }

    @Operation(summary = "激活预览（确认页展示账号，不消费 code）| Activation preview for the confirmation page, never consumes the code")
    @GetMapping("active/preview")
    public PasswordResetPreviewResp activePreview(@RequestParam @NotBlank String code) {
        return userService.previewActive(code);
    }

    @Operation(summary = "忘记密码 | Forgot Password")
    @PostMapping("password/forgot")
    public String forgotPassword(@RequestParam @NotBlank String email) {
        userService.forgotPassword(email);
        return SpringUtil.getMessage("AUTH_FORGOT_EMAIL_SENT");
    }


    @Operation(summary = "重置密码链接（旧邮件链接，重定向到前端确认页）| Legacy password reset link, redirects to the frontend confirmation page")
    @GetMapping("/password/reset")
    public void resetPasswordCompat(@RequestParam("code") String code, HttpServletResponse response) throws IOException {
        response.sendRedirect(adiProperties.getFrontendUrl() + "/#/password-reset?code=" + URLEncoder.encode(code, StandardCharsets.UTF_8));
    }

    @Operation(summary = "重置密码预览（确认页展示账号，不消费 code）| Reset preview for the confirmation page, never consumes the code")
    @GetMapping("/password/reset/preview")
    public PasswordResetPreviewResp resetPasswordPreview(@RequestParam @NotBlank String code) {
        return userService.previewReset(code);
    }

    @Operation(summary = "重置密码确认 | Confirm Password Reset")
    @PostMapping("/password/reset")
    public String resetPassword(@RequestParam @NotBlank String code) {
        userService.resetPassword(code);
        return SpringUtil.getMessage("AUTH_RESET_DONE");
    }

    @Operation(summary = "登录 | Login")
    @PostMapping("login")
    public LoginResp login(@Validated @RequestBody LoginReq loginReq, HttpServletResponse response) {
        LoginResp loginResp = userService.login(loginReq);
        response.setHeader(AUTHORIZATION, loginResp.getToken());
        Cookie cookie = new Cookie(AUTHORIZATION, loginResp.getToken());
        response.addCookie(cookie);
        return loginResp;
    }

    /**
     * 登录验证码与注册验证码保持一致：显式 4 位，不用 HappyCaptcha 的默认 5 位
     * <p>
     * The login captcha matches the registration captcha: 4 characters explicitly, not HappyCaptcha's default of 5
     */
    @Operation(summary = "获取登录验证码 | Get Login Captcha")
    @GetMapping("/login/captcha")
    public void captcha(@RequestParam @Length(min = 32) String captchaId, HttpServletRequest request, HttpServletResponse response) {
        HappyCaptcha happyCaptcha = HappyCaptcha.require(request, response)
                .type(CaptchaType.WORD_NUMBER_UPPER).length(AdiConstant.AUTH_CAPTCHA_LENGTH).build().finish();
        String captchaCode = happyCaptcha.getCode();
        userService.cacheLoginCaptcha(captchaId, captchaCode);
        happyCaptcha.output();
    }

    @Operation(summary = "搜索引擎列表 | Search Engine List")
    @GetMapping(value = "/search-engine/list")
    public List<SearchEngineInfo> engines() {
        return SearchEngineServiceContext.getAllService().values().stream().map(item -> {
            SearchEngineInfo info = new SearchEngineInfo();
            info.setEnable(item.isEnabled());
            info.setName(item.getEngineName());
            return info;
        }).toList();
    }
}
