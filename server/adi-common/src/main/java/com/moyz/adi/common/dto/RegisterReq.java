package com.moyz.adi.common.dto;

import com.moyz.adi.common.cosntant.AdiConstant;
import io.swagger.v3.oas.annotations.Parameter;
import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.validation.constraints.Email;
import jakarta.validation.constraints.NotBlank;
import lombok.Data;
import org.hibernate.validator.constraints.Length;

@Schema(name = "注册请求参数 | Registration Request Parameters")
@Data
public class RegisterReq {

    @Parameter(description = "邮箱 | Email")
    @NotBlank
    @Email
    private String email;

    @Parameter(description = "密码 | Password")
    @NotBlank
    private String password;

    @Parameter(description = "验证码ID | Captcha ID")
    @Length(min = 32)
    private String captchaId;

    @Parameter(description = "验证码 | Captcha Code")
    @Length(min = AdiConstant.AUTH_CAPTCHA_LENGTH, max = AdiConstant.AUTH_CAPTCHA_LENGTH)
    private String captchaCode;
}
