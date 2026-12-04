package com.moyz.adi.common.config;

import com.moyz.adi.common.base.BaseResponse;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.util.SpringUtil;
import jakarta.annotation.Resource;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.validation.ConstraintViolationException;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.MediaType;
import org.springframework.validation.BindingResult;
import org.springframework.web.bind.MethodArgumentNotValidException;
import org.springframework.web.bind.annotation.ExceptionHandler;
import org.springframework.web.bind.annotation.RestControllerAdvice;
import org.springframework.web.method.annotation.HandlerMethodValidationException;
import org.springframework.web.servlet.resource.NoResourceFoundException;
import tools.jackson.databind.ObjectMapper;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.Map;

@Slf4j
@RestControllerAdvice
public class GlobalExceptionHandler {

    @Resource
    private ObjectMapper objectMapper;

    /**
     * 参数校验异常
     */
    @ExceptionHandler(MethodArgumentNotValidException.class)
    private void handleMethodArgumentNotValidException(
            final MethodArgumentNotValidException exception, HttpServletResponse response) throws IOException {
        Map<Object, Object> error = wrapperError(exception.getBindingResult());
        log.error("Parameter validation error:{}", error);
        writeJson(response, new BaseResponse(ErrorEnum.A_PARAMS_ERROR.getCode(), SpringUtil.getMessage(ErrorEnum.A_PARAMS_ERROR.getInfo()), error));
    }

    /**
     * 方法参数校验异常（如 @RequestParam @NotBlank 为空），与 @RequestBody 校验返回同一错误码
     * <p>
     * Method-level validation failures (e.g. a blank @RequestParam @NotBlank) share the A_PARAMS_ERROR code
     */
    @ExceptionHandler(HandlerMethodValidationException.class)
    private void handleHandlerMethodValidationException(
            final HandlerMethodValidationException exception, HttpServletResponse response) throws IOException {
        log.error("Method parameter validation error:{}", exception.getMessage());
        writeJson(response, new BaseResponse(ErrorEnum.A_PARAMS_ERROR.getCode(), SpringUtil.getMessage(ErrorEnum.A_PARAMS_ERROR.getInfo()), null));
    }

    /**
     * AOP 方法校验异常（类级 @Validated 且校验由 AOP 代理执行时抛出）
     * <p>
     * AOP method-validation failures thrown when class-level @Validated proxies the call
     */
    @ExceptionHandler(ConstraintViolationException.class)
    private void handleConstraintViolationException(
            final ConstraintViolationException exception, HttpServletResponse response) throws IOException {
        log.error("Constraint violation:{}", exception.getMessage());
        writeJson(response, new BaseResponse(ErrorEnum.A_PARAMS_ERROR.getCode(), SpringUtil.getMessage(ErrorEnum.A_PARAMS_ERROR.getInfo()), null));
    }

    @ExceptionHandler(BaseException.class)
    private void handleBaseException(final BaseException exception, HttpServletResponse response) throws IOException {
        log.error("Business exception intercepted:{}", exception);
        writeJson(response, new BaseResponse(exception.getCode(), exception.getInfo(), exception.getData()));
    }

    /**
     * 路由不存在（含前后端版本不一致时的旧接口调用），返回 404 语义而不是「全局异常」
     * <p>
     * A missing route (including calls to an endpoint the deployed backend does not have yet) reports a
     * not-found error instead of masquerading as a server-side failure
     */
    @ExceptionHandler(NoResourceFoundException.class)
    private void handleNoResourceFoundException(final NoResourceFoundException exception, HttpServletResponse response) throws IOException {
        log.warn("No handler found:{}", exception.getResourcePath());
        writeJson(response, new BaseResponse(ErrorEnum.A_URL_NOT_FOUND.getCode(), SpringUtil.getMessage(ErrorEnum.A_URL_NOT_FOUND.getInfo()), null));
    }

    /**
     * 兜底
     */
    @ExceptionHandler(Exception.class)
    private void handleException(final Exception exception, HttpServletResponse response) throws IOException {
        log.error("Global exception intercepted:", exception);
        writeJson(response, new BaseResponse(ErrorEnum.B_GLOBAL_ERROR.getCode(), SpringUtil.getMessage(ErrorEnum.B_GLOBAL_ERROR.getInfo()), null));
    }

    /**
     * Write JSON directly to the response without content negotiation,
     * so SSE endpoints (Accept: text/event-stream) can still receive a JSON error body.
     */
    private void writeJson(HttpServletResponse response, BaseResponse<?> resp) throws IOException {
        response.setContentType(MediaType.APPLICATION_JSON_VALUE);
        response.setCharacterEncoding(StandardCharsets.UTF_8.name());
        response.getWriter().write(objectMapper.writeValueAsString(resp));
    }

    private Map<Object, Object> wrapperError(BindingResult result) {
        Map<Object, Object> errorMap = new HashMap<>(5);
        result.getFieldErrors().forEach(x -> errorMap.put(x.getField(), x.getDefaultMessage()));
        result.getGlobalErrors().forEach(x -> errorMap.put(x.getObjectName(), x.getDefaultMessage()));
        return errorMap;
    }
}
