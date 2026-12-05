package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.baomidou.mybatisplus.spring.service.impl.ServiceImpl;
import com.baomidou.mybatisplus.extension.toolkit.ChainWrappers;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.config.AdiProperties;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.cosntant.RedisKeyConstant;
import com.moyz.adi.common.dto.*;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.enums.UserStatusEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.helper.AdiMailSender;
import com.moyz.adi.common.mapper.UserMapper;
import com.moyz.adi.common.util.*;
import com.moyz.adi.common.vo.CostStat;
import com.moyz.adi.common.vo.TokenCostStatistic;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import org.jetbrains.annotations.NotNull;
import org.mindrot.jbcrypt.BCrypt;
import org.springframework.beans.BeanUtils;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.cache.annotation.Cacheable;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.stereotype.Service;
import jakarta.servlet.http.HttpServletRequest;

import java.text.MessageFormat;
import java.time.LocalDateTime;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.TimeUnit;

import static com.moyz.adi.common.cosntant.RedisKeyConstant.*;
import static com.moyz.adi.common.enums.ErrorEnum.*;

/**
 * <p>
 * User service implementation class
 * </p>
 *
 * @author moyz
 * @since 2023-04-11
 */
@Slf4j
@Service
public class UserService extends ServiceImpl<UserMapper, User> {

    @Resource
    private UserDayCostService userDayCostService;

    @Resource
    private AdiMailSender adiMailSender;

    @Resource
    private StringRedisTemplate stringRedisTemplate;

    @Resource
    private CharacterService characterService;

    @Resource
    private AdiProperties adiProperties;

    /**
     * 待确认的重置：目标账号与新密码
     * <p>
     * A pending reset: the target account and its new password
     */
    private record PendingReset(User target, String newPassword) {
    }

    /**
     * 通过邮箱获取用户|Get user by email
     *
     * @param email 邮箱|email
     * @return 用户|user
     */
    public User getByEmail(String email) {
        if (StringUtils.isBlank(email)) {
            throw new BaseException(ErrorEnum.A_PARAMS_ERROR);
        }
        return this.lambdaQuery().eq(User::getEmail, email).eq(User::getIsDeleted, false).oneOpt().orElseThrow(() -> new BaseException(A_USER_NOT_EXIST));
    }

    /**
     * 发起重置密码：生成随机新密码并邮件告知，用户在前端确认页点击后才生效；1 小时内同一邮箱最多 3 次。重复发起时：
     * 1. 复用同一邮箱当前的待确认 code 与新密码，但 code 必须仍归属该账号（软删后重新注册会换 id，旧 code 不复用）；
     * 2. 三个 Redis 键同步续到同一有效期，保证邮件声称的 8 小时真实有效。
     * <p>
     * Initiate password reset: a random new password is generated and emailed, taking effect only after the user confirms on the frontend page; max 3 requests per email per hour. On repeat requests:
     * 1. The pending code and password are reused, but only if the code still belongs to this account
     * 2. All three Redis keys renew together so the 8-hour validity stated in the mail stays true.
     *
     * @param email 注册邮箱|the registered email
     */
    public void forgotPassword(String email) {
        String limitKey = MessageFormat.format(FIND_MY_PASSWORD_LIMIT, email);
        Long count = stringRedisTemplate.opsForValue().increment(limitKey);
        if (count != null && count == 1) {
            stringRedisTemplate.expire(limitKey, 1, TimeUnit.HOURS);
        }
        if (count != null && count > AdiConstant.FORGOT_PASSWORD_MAX_PER_HOUR) {
            throw new BaseException(A_FORGOT_TOO_FREQUENT);
        }
        User user = getByEmail(email);
        String latestKey = MessageFormat.format(FIND_MY_PASSWORD_LATEST, email);
        String pendingCode = stringRedisTemplate.opsForValue().get(latestKey);
        String pendingTemp = StringUtils.isNotBlank(pendingCode)
                ? stringRedisTemplate.opsForValue().get(MessageFormat.format(USER_FIND_PASSWORD_TEMP, pendingCode))
                : null;
        String pendingUserId = StringUtils.isNotBlank(pendingCode)
                ? stringRedisTemplate.opsForValue().get(MessageFormat.format(FIND_MY_PASSWORD, pendingCode))
                : null;
        String code;
        String tempPassword;
        boolean reusable = StringUtils.isNoneBlank(pendingCode, pendingTemp, pendingUserId)
                && pendingUserId.equals(user.getId().toString());
        if (reusable) {
            code = pendingCode;
            tempPassword = pendingTemp;
            String key = MessageFormat.format(FIND_MY_PASSWORD, code);
            String tempKey = MessageFormat.format(USER_FIND_PASSWORD_TEMP, code);
            stringRedisTemplate.opsForValue().set(key, pendingUserId, AdiConstant.AUTH_ACTIVE_CODE_EXPIRE, TimeUnit.HOURS);
            stringRedisTemplate.opsForValue().set(tempKey, tempPassword, AdiConstant.AUTH_ACTIVE_CODE_EXPIRE, TimeUnit.HOURS);
            stringRedisTemplate.opsForValue().set(latestKey, code, AdiConstant.AUTH_ACTIVE_CODE_EXPIRE, TimeUnit.HOURS);
        } else {
            code = AesUtil.generateRandomKey();
            tempPassword = AesUtil.generateRandomKey();
            String key = MessageFormat.format(FIND_MY_PASSWORD, code);
            String tempKey = MessageFormat.format(USER_FIND_PASSWORD_TEMP, code);
            stringRedisTemplate.opsForValue().set(key, user.getId().toString(), AdiConstant.AUTH_ACTIVE_CODE_EXPIRE, TimeUnit.HOURS);
            stringRedisTemplate.opsForValue().set(tempKey, tempPassword, AdiConstant.AUTH_ACTIVE_CODE_EXPIRE, TimeUnit.HOURS);
            stringRedisTemplate.opsForValue().set(latestKey, code, AdiConstant.AUTH_ACTIVE_CODE_EXPIRE, TimeUnit.HOURS);
        }
        String resetLink = adiProperties.getFrontendUrl() + "/#/password-reset?code=" + code;
        String subject = SpringUtil.getMessage("mail.resetPasswordSubject");
        String body = MessageFormat.format(SpringUtil.getMessage("mail.resetPasswordBody"), tempPassword, AdiConstant.AUTH_ACTIVE_CODE_EXPIRE, resetLink);
        adiMailSender.sendHtml(subject, body, email);
    }

    /**
     * 注册，返回结果提示的消息 key：全新注册与重发激活邮件返回不同 key
     * <p>
     * Register and return the message key of the result notice: a fresh registration and a re-sent activation email yield different keys
     *
     * @param email     邮箱|email
     * @param password  密码|password
     * @param captchaId 验证码ID|captcha ID
     * @param captcha   验证码|captcha
     * @return 消息 key|message key
     */
    public String register(String email, String password, String captchaId, String captcha) {
        String captchaIdKey = MessageFormat.format(AUTH_REGISTER_CAPTCHA_ID, captchaId);
        String captchaInCache = stringRedisTemplate.opsForValue().get(captchaIdKey);
        if (StringUtils.isBlank(captchaInCache) || !captchaInCache.equalsIgnoreCase(captcha)) {
            throw new BaseException(A_LOGIN_CAPTCHA_ERROR);
        }
        stringRedisTemplate.delete(captchaIdKey);
        assertPasswordPolicy(password);

        User user = ChainWrappers.lambdaQueryChain(baseMapper).eq(User::getEmail, email).eq(User::getIsDeleted, false).one();
        if (null != user && user.getUserStatus() == UserStatusEnum.NORMAL) {
            throw new BaseException(A_USER_EXIST);
        }
        if (null != user) {
            sendActiveEmail(email);
            return "AUTH_REGISTER_ALREADY_EXISTS_RESENT";
        }

        sendActiveEmail(email);

        String hashed = BCrypt.hashpw(password, BCrypt.gensalt());

        User newOne = new User();
        newOne.setName(StringUtils.substringBefore(email, "@"));
        newOne.setUuid(UuidUtil.createShort());
        newOne.setEmail(email);
        newOne.setPassword(hashed);
        newOne.setUserStatus(UserStatusEnum.WAIT_CONFIRM);
        baseMapper.insert(newOne);

        characterService.createDefault(newOne.getId());
        return "AUTH_REGISTER_EMAIL_SENT";
    }

    /**
     * 重置密码确认：设为邮件中的新密码并吊销全部会话，code 一次性
     * <p>
     * Confirm password reset: applies the emailed new password, revokes all sessions; the code is single-use
     *
     * @param code 重置码|reset code
     */
    public void resetPassword(String code) {
        PendingReset pending = resolvePendingReset(code);
        Long userId = pending.target().getId();
        revokeAllTokens(userId);
        User updateUser = new User();
        updateUser.setId(userId);
        updateUser.setPassword(BCrypt.hashpw(pending.newPassword(), BCrypt.gensalt()));
        baseMapper.updateById(updateUser);
        revokeAllTokens(userId);
        stringRedisTemplate.delete(MessageFormat.format(FIND_MY_PASSWORD, code));
        stringRedisTemplate.delete(MessageFormat.format(USER_FIND_PASSWORD_TEMP, code));
        stringRedisTemplate.delete(MessageFormat.format(FIND_MY_PASSWORD_LATEST, pending.target().getEmail()));
    }

    /**
     * 预览重置目标账号，供确认页显示「正在重置哪个账号」；只读，不消费 code
     * <p>
     * Preview the reset target so the confirmation page can show which account is being reset; read-only, never consumes the code
     *
     * @param code 重置码|reset code
     * @return 账号名字与邮箱|the account name and email
     */
    public PasswordResetPreviewResp previewReset(String code) {
        User target = resolvePendingReset(code).target();
        PasswordResetPreviewResp resp = new PasswordResetPreviewResp();
        resp.setName(target.getName());
        resp.setEmail(target.getEmail());
        return resp;
    }

    /**
     * 校验重置码并读取待生效的新密码，不消费 code
     * <p>
     * Validates the reset code and reads the pending new password without consuming the code
     */
    private PendingReset resolvePendingReset(String code) {
        String userId = stringRedisTemplate.opsForValue().get(MessageFormat.format(FIND_MY_PASSWORD, code));
        String newPassword = stringRedisTemplate.opsForValue().get(MessageFormat.format(USER_FIND_PASSWORD_TEMP, code));
        if (StringUtils.isBlank(userId) || StringUtils.isBlank(newPassword)) {
            throw new BaseException(A_FIND_PASSWORD_CODE_ERROR);
        }
        User target = getById(Long.parseLong(userId));
        if (null == target || Boolean.TRUE.equals(target.getIsDeleted())) {
            throw new BaseException(A_FIND_PASSWORD_CODE_ERROR);
        }
        return new PendingReset(target, newPassword);
    }

    /**
     * 修改密码|Modify password
     *
     * @param oldPassword 旧密码|old password
     * @param newPassword 新密码|new password
     */
    public void modifyPassword(String oldPassword, String newPassword) {
        User user = ThreadContext.getExistCurrentUser();

        if (!BCrypt.checkpw(oldPassword, user.getPassword())) {
            throw new BaseException(A_OLD_PASSWORD_INVALID);
        }

        assertPasswordPolicy(newPassword);
        String hashed = BCrypt.hashpw(newPassword, BCrypt.gensalt());
        User updateUser = new User();
        updateUser.setId(user.getId());
        updateUser.setPassword(hashed);
        baseMapper.updateById(updateUser);
        revokeOtherTokens(user.getId(), ThreadContext.getToken());
    }

    /**
     * 激活|Activate
     *
     * @param activeCode 激活码|activation code
     */
    public void active(String activeCode) {
        User user = resolveActiveTarget(activeCode);
        stringRedisTemplate.delete(MessageFormat.format(AUTH_ACTIVE_CODE, activeCode));
        User updateUser = new User();
        updateUser.setId(user.getId());
        updateUser.setUserStatus(UserStatusEnum.NORMAL);
        updateUser.setActiveTime(LocalDateTime.now());
        baseMapper.updateById(updateUser);
    }

    /**
     * 预览激活目标账号，供确认页显示「正在激活哪个账号」并提前暴露无效链接；只读，不消费 code
     * <p>
     * Preview the activation target so the confirmation page can show which account is being activated and surface a dead link up front; read-only, never consumes the code
     *
     * @param activeCode 激活码|activation code
     * @return 账号名字与邮箱|the account name and email
     */
    public PasswordResetPreviewResp previewActive(String activeCode) {
        User user = resolveActiveTarget(activeCode);
        PasswordResetPreviewResp resp = new PasswordResetPreviewResp();
        resp.setName(user.getName());
        resp.setEmail(user.getEmail());
        return resp;
    }

    /**
     * 校验激活码并返回目标用户，不消费 code
     * <p>
     * Validates the activation code and returns the target user without consuming the code
     */
    private User resolveActiveTarget(String activeCode) {
        String email = stringRedisTemplate.opsForValue().get(MessageFormat.format(AUTH_ACTIVE_CODE, activeCode));
        if (StringUtils.isBlank(email)) {
            throw new BaseException(A_ACTIVE_CODE_INVALID);
        }
        User user = this.lambdaQuery().eq(User::getEmail, email).eq(User::getIsDeleted, false).oneOpt().orElse(null);
        if (null == user) {
            throw new BaseException(A_USER_NOT_EXIST);
        }
        if (user.getUserStatus() == UserStatusEnum.FREEZE) {
            throw new BaseException(A_USER_FREEZE);
        }
        return user;
    }

    /**
     * 通过UUID激活|Activate by UUID
     *
     * @param uuid 用户UUID|user UUID
     */
    public void activeByUuid(String uuid) {
        User user = this.getByUuidOrThrow(uuid);
        User updateUser = new User();
        updateUser.setId(user.getId());
        updateUser.setUserStatus(UserStatusEnum.NORMAL);
        updateUser.setActiveTime(LocalDateTime.now());
        baseMapper.updateById(updateUser);
    }

    /**
     * 冻结用户|Freeze user
     *
     * @param uuid 用户UUID|user UUID
     */
    public void freeze(String uuid) {
        User user = this.getByUuidOrThrow(uuid);
        User current = ThreadContext.getExistCurrentUser();
        if (current.getId().equals(user.getId())) {
            throw new BaseException(A_OPT_ON_SELF_FORBIDDEN);
        }
        revokeAllTokens(user.getId());
        User updateUser = new User();
        updateUser.setId(user.getId());
        updateUser.setUserStatus(UserStatusEnum.FREEZE);
        baseMapper.updateById(updateUser);
        revokeAllTokens(user.getId());
    }

    /**
     * 编辑用户|Edit user
     *
     * @param userEditReq 用户编辑请求|user edit request
     */
    public void editUser(UserEditReq userEditReq) {
        User user = this.getByUuidOrThrow(userEditReq.getUuid());
        User current = ThreadContext.getExistCurrentUser();
        boolean passwordChanged = StringUtils.isNotBlank(userEditReq.getPassword());
        boolean statusChanged = null != userEditReq.getUserStatus() && !userEditReq.getUserStatus().equals(user.getUserStatus());
        boolean adminChanged = null != userEditReq.getIsAdmin() && !userEditReq.getIsAdmin().equals(user.getIsAdmin());
        if (current.getId().equals(user.getId())
                && (adminChanged && Boolean.FALSE.equals(userEditReq.getIsAdmin())
                || statusChanged && (UserStatusEnum.NORMAL != userEditReq.getUserStatus()
                || UserStatusEnum.NORMAL != user.getUserStatus()))) {
            throw new BaseException(A_OPT_ON_SELF_FORBIDDEN);
        }
        boolean credentialsChanged = passwordChanged || statusChanged || adminChanged;
        User editUser = new User();
        editUser.setId(user.getId());
        BeanUtils.copyProperties(userEditReq, editUser);
        if (passwordChanged) {
            assertPasswordPolicy(userEditReq.getPassword());
            editUser.setPassword(BCrypt.hashpw(userEditReq.getPassword(), BCrypt.gensalt()));
        } else {
            editUser.setPassword(null);
        }
        if (credentialsChanged) {
            revokeAllTokens(user.getId());
        }
        baseMapper.updateById(editUser);
        if (credentialsChanged) {
            revokeAllTokens(user.getId());
        }
    }

    /**
     * 登录。密码错误只回统一文案；冻结则吊销全部令牌；凭证在登录期间被更换则拒绝
     * <p>
     * Login. Wrong password yields the generic message; frozen accounts get all tokens revoked; a credential rotated mid-login is rejected
     *
     * @param loginReq 登录请求|login request
     * @return 登录响应|login response
     */
    public LoginResp login(LoginReq loginReq) {
        //captcha check
        String failCountKey = MessageFormat.format(RedisKeyConstant.LOGIN_FAIL_COUNT, loginReq.getEmail());
        int passwordFailCount = 0;
        String failCountVal = stringRedisTemplate.opsForValue().get(failCountKey);
        if (StringUtils.isNotBlank(failCountVal)) {
            passwordFailCount = Integer.parseInt(failCountVal);
        }
        if (passwordFailCount >= AdiConstant.LOGIN_MAX_FAIL_TIMES) {
            if (StringUtils.isAnyBlank(loginReq.getCaptchaCode(), loginReq.getCaptchaId())) {
                String captchaId = setAndGetLoginCaptchaId();
                LoginResp loginResp = new LoginResp();
                loginResp.setCaptchaId(captchaId);
                throw new BaseException(ErrorEnum.A_LOGIN_ERROR_MAX).setData(loginResp);
            }
            String captchaIdKey = MessageFormat.format(AUTH_LOGIN_CAPTCHA_ID, loginReq.getCaptchaId());
            String captcha = stringRedisTemplate.opsForValue().get(captchaIdKey);
            if (StringUtils.isBlank(captcha) || !captcha.equalsIgnoreCase(loginReq.getCaptchaCode())) {
                throw new BaseException(A_LOGIN_CAPTCHA_ERROR);
            }
        }
        //captcha check end

        User user = this.lambdaQuery().eq(User::getIsDeleted, false).eq(User::getEmail, loginReq.getEmail()).oneOpt().orElseThrow(() -> new BaseException(ErrorEnum.A_USER_NOT_EXIST));
        if (user.getUserStatus() == UserStatusEnum.WAIT_CONFIRM) {
            throw new BaseException(ErrorEnum.A_USER_WAIT_CONFIRM);
        }
        if (!BCrypt.checkpw(loginReq.getPassword(), user.getPassword())) {

            //计算错误次数并判断下次登录是否要输入验证码
            passwordFailCount = passwordFailCount + 1;
            stringRedisTemplate.opsForValue().set(failCountKey, String.valueOf(passwordFailCount), AdiConstant.USER_TOKEN_EXPIRE, TimeUnit.HOURS);

            throw new BaseException(ErrorEnum.A_LOGIN_ERROR);
        }
        if (!isActive(user)) {
            revokeAllTokens(user.getId());
            throw new BaseException(A_USER_FREEZE);
        }

        //login success
        stringRedisTemplate.delete(failCountKey);
        String token = setLoginToken(user);
        User latest = getById(user.getId());
        if (!isActive(latest)) {
            revokeAllTokens(user.getId());
            throw new BaseException(A_USER_FREEZE);
        }
        if (!Objects.equals(latest.getPassword(), user.getPassword())
                && !BCrypt.checkpw(loginReq.getPassword(), latest.getPassword())) {
            revokeAllTokens(user.getId());
            throw new BaseException(ErrorEnum.A_LOGIN_ERROR);
        }
        LoginResp loginResp = new LoginResp();
        loginResp.setToken(token);
        BeanUtils.copyProperties(user, loginResp);
        return loginResp;
    }

    /**
     * 设置并获取登录验证码ID|Set and get login captcha ID
     *
     * @return 登录验证码ID|login captcha ID
     */
    public String setAndGetLoginCaptchaId() {
        String captchaId = UuidUtil.createShort();
        String captchaIdKey = MessageFormat.format(AUTH_LOGIN_CAPTCHA_ID, captchaId);
        stringRedisTemplate.opsForValue().set(captchaIdKey, captchaId, AdiConstant.AUTH_CAPTCHA_ID_EXPIRE, TimeUnit.HOURS);
        return captchaId;
    }

    /**
     * 缓存登录验证码|Cache login captcha
     *
     * @param captchaId 验证码ID|captcha ID
     * @param captcha   验证码|captcha
     */
    public void cacheLoginCaptcha(String captchaId, String captcha) {
        String captchaIdKey = MessageFormat.format(AUTH_LOGIN_CAPTCHA_ID, captchaId);
        stringRedisTemplate.opsForValue().set(captchaIdKey, captcha, AdiConstant.AUTH_CAPTCHA_ID_EXPIRE, TimeUnit.HOURS);
    }

    /**
     * 缓存注册验证码|Cache register captcha
     *
     * @param captchaId 验证码ID|captcha ID
     * @param captcha   验证码|captcha
     */
    public void cacheRegisterCaptcha(String captchaId, String captcha) {
        String captchaIdKey = MessageFormat.format(AUTH_REGISTER_CAPTCHA_ID, captchaId);
        stringRedisTemplate.opsForValue().set(captchaIdKey, captcha, AdiConstant.AUTH_CAPTCHA_ID_EXPIRE, TimeUnit.HOURS);
    }

    /**
     * 获取配置|Get config
     *
     * @return 配置响应|config response
     */
    public ConfigResp getConfig(HttpServletRequest request) {
        ConfigResp result = new ConfigResp();
        User user = ThreadContext.getCurrentUser();

        //User quota
        result.setUserQuota(UserQuota.builder().requestTimesByDay(user.getQuotaByRequestDaily()).requestTimesByMonth(user.getQuotaByRequestMonthly()).drawByDay(user.getQuotaByImageDaily()).drawByMonth(user.getQuotaByImageMonthly()).tokenByDay(user.getQuotaByTokenDaily()).tokenByMonth(user.getQuotaByTokenMonthly()).build());
        //User cost
        CostStatResp quotaCostResp = new CostStatResp();
        setPaidCostStat(user, quotaCostResp);
        setFreeCostStat(user, quotaCostResp);
        result.setQuotaCost(quotaCostResp);
        String acceptLanguage = request != null ? request.getHeader("Accept-Language") : null;
        String effectiveLocale = resolveLocale(user, acceptLanguage);
        result.setLocale(effectiveLocale);
        return result;
    }

    /**
     * Resolve effective locale: User locale > Accept-Language > Config default
     */
    private String resolveLocale(User user, String acceptLanguage) {
        if (StringUtils.isNotBlank(user.getLocale())) {
            return user.getLocale();
        }
        if (StringUtils.isNotBlank(acceptLanguage)) {
            String lang = acceptLanguage.split(",")[0].trim().toLowerCase();
            if (lang.startsWith("zh")) {
                return "zh-CN";
            }
            if (lang.startsWith("en")) {
                return "en-US";
            }
        }
        String configLocale = SysConfigService.getByKey(AdiConstant.SysConfigKey.DEFAULT_LOCALE);
        if (StringUtils.isNotBlank(configLocale)) {
            return configLocale;
        }
        return "zh-CN";
    }

    /**
     * 设置付费费用统计|Set paid cost statistics
     *
     * @param user          用户|user
     * @param quotaCostResp 配额费用响应|quota cost response
     */
    private void setPaidCostStat(User user, CostStatResp quotaCostResp) {
        CostStat cost = userDayCostService.costStatByUser(user.getId(), false);
        quotaCostResp.setPaidTokenCost(TokenCostStatistic.builder().todayTokenCost(cost.getTextTokenCostByDay()).monthTokenCost(cost.getTextTokenCostByMonth()).build());
        quotaCostResp.setPaidRequestTimes(RequestTimesStatistic.builder().todayRequestTimes(cost.getTextRequestTimesByDay()).monthRequestTimes(cost.getTextRequestTimesByMonth()).build());
        quotaCostResp.setPaidDrawTimes(DrawTimesStatistic.builder().todayDrawTimes(cost.getDrawTimesByDay()).monthDrawTimes(cost.getDrawTimesByMonth()).build());
    }

    /**
     * 设置免费费用统计|Set free cost statistics
     *
     * @param user          用户|user
     * @param quotaCostResp 配额费用响应|quota cost response
     */
    private void setFreeCostStat(@NotNull User user, CostStatResp quotaCostResp) {
        CostStat cost = userDayCostService.costStatByUser(user.getId(), true);
        quotaCostResp.setFreeTokenCost(TokenCostStatistic.builder().todayTokenCost(cost.getTextTokenCostByDay()).monthTokenCost(cost.getTextTokenCostByMonth()).build());
        quotaCostResp.setFreeRequestTimes(RequestTimesStatistic.builder().todayRequestTimes(cost.getTextRequestTimesByDay()).monthRequestTimes(cost.getTextRequestTimesByMonth()).build());
        quotaCostResp.setFreeDrawTimes(DrawTimesStatistic.builder().todayDrawTimes(cost.getDrawTimesByDay()).monthDrawTimes(cost.getDrawTimesByMonth()).build());
    }

    /**
     * 更新配置|Update config
     *
     * @param userUpdateReq 用户更新请求|user update request
     */
    public void updateConfig(UserUpdateReq userUpdateReq) {
        Long userId = ThreadContext.getCurrentUserId();
        User user = new User();
        user.setId(userId);
        BeanUtils.copyProperties(userUpdateReq, user);
        baseMapper.updateById(user);

        // Refresh Redis cache with latest data from DB
        User updatedUser = baseMapper.selectById(userId);
        String token = ThreadContext.getToken();
        String tokenKey = MessageFormat.format(USER_TOKEN, token);
        stringRedisTemplate.opsForValue().set(tokenKey, JsonUtil.toJson(updatedUser), AdiConstant.USER_TOKEN_EXPIRE, TimeUnit.HOURS);
        String tokensKey = MessageFormat.format(USER_TOKENS, userId);
        stringRedisTemplate.opsForSet().add(tokensKey, token);
        stringRedisTemplate.expire(tokensKey, AdiConstant.USER_TOKEN_EXPIRE, TimeUnit.HOURS);
        User entry = ThreadContext.getCurrentUser();
        User latest = baseMapper.selectById(userId);
        if (null == latest || null == entry
                || !Objects.equals(latest.getPassword(), entry.getPassword())
                || !Objects.equals(latest.getUserStatus(), entry.getUserStatus())
                || !Objects.equals(latest.getIsAdmin(), entry.getIsAdmin())) {
            revokeToken(token, userId);
        }
    }

    /**
     * 注销|Logout
     */
    public void logout() {
        String token = ThreadContext.getToken();
        if (null == token) {
            log.warn("logout token is null");
            return;
        }
        String tokenKey = MessageFormat.format(USER_TOKEN, token);
        stringRedisTemplate.delete(tokenKey);
        User user = ThreadContext.getCurrentUser();
        if (null != user) {
            stringRedisTemplate.opsForSet().remove(MessageFormat.format(USER_TOKENS, user.getId()), token);
        }
    }

    /**
     * 吊销用户的全部令牌
     * <p>
     * Revoke all tokens of the user
     *
     * @param userId 用户ID|user ID
     */
    public void revokeAllTokens(Long userId) {
        String tokensKey = MessageFormat.format(USER_TOKENS, userId);
        Set<String> tokens = stringRedisTemplate.opsForSet().members(tokensKey);
        if (null != tokens && !tokens.isEmpty()) {
            List<String> tokenKeys = tokens.stream().map(t -> MessageFormat.format(USER_TOKEN, t)).toList();
            stringRedisTemplate.delete(tokenKeys);
            stringRedisTemplate.opsForSet().remove(tokensKey, tokens.toArray(new String[0]));
        }
    }

    /**
     * 吊销用户除指定令牌外的全部令牌（keepToken 为空时退化为全部吊销）
     * <p>
     * Revoke all tokens of the user except the given one (an empty keepToken revokes everything)
     *
     * @param userId    用户ID|user ID
     * @param keepToken 保留的令牌|the token to keep
     */
    public void revokeOtherTokens(Long userId, String keepToken) {
        String tokensKey = MessageFormat.format(USER_TOKENS, userId);
        Set<String> tokens = stringRedisTemplate.opsForSet().members(tokensKey);
        if (null == tokens || tokens.isEmpty()) {
            return;
        }
        List<String> others = tokens.stream().filter(t -> !Objects.equals(t, keepToken)).toList();
        if (others.isEmpty()) {
            return;
        }
        List<String> tokenKeys = others.stream().map(t -> MessageFormat.format(USER_TOKEN, t)).toList();
        stringRedisTemplate.delete(tokenKeys);
        stringRedisTemplate.opsForSet().remove(tokensKey, others.toArray(new String[0]));
    }

    /**
     * 撤回单个令牌并从登记册移除
     * <p>
     * Revoke a single token and remove it from the registry
     *
     * @param token  令牌|the token
     * @param userId 用户ID|user ID
     */
    private void revokeToken(String token, Long userId) {
        stringRedisTemplate.delete(MessageFormat.format(USER_TOKEN, token));
        stringRedisTemplate.opsForSet().remove(MessageFormat.format(USER_TOKENS, userId), token);
    }

    /**
     * 设置用户的登录令牌|Set the login token for the user
     *
     * @param user 要设置登录令牌的用户|the user for whom the login token is being set
     * @return 生成的登录令牌|the generated login token
     */
    private int parseIntConfig(String key) {
        String value = LocalCache.CONFIGS.get(key);
        if (value == null) {
            throw new IllegalStateException("System config missing: " + key);
        }
        try {
            return Integer.parseInt(value);
        } catch (NumberFormatException e) {
            throw new IllegalStateException("System config format error: " + key + "=" + value, e);
        }
    }

    private String setLoginToken(User user) {
        if (user.getQuotaByTokenDaily() == 0) {
            user.setQuotaByTokenDaily(parseIntConfig(AdiConstant.SysConfigKey.QUOTA_BY_TOKEN_DAILY));
        }
        if (user.getQuotaByTokenMonthly() == 0) {
            user.setQuotaByTokenMonthly(parseIntConfig(AdiConstant.SysConfigKey.QUOTA_BY_TOKEN_MONTHLY));
        }
        if (user.getQuotaByRequestDaily() == 0) {
            user.setQuotaByRequestDaily(parseIntConfig(AdiConstant.SysConfigKey.QUOTA_BY_REQUEST_DAILY));
        }
        if (user.getQuotaByRequestMonthly() == 0) {
            user.setQuotaByRequestMonthly(parseIntConfig(AdiConstant.SysConfigKey.QUOTA_BY_REQUEST_MONTHLY));
        }
        if (user.getQuotaByImageDaily() == 0) {
            user.setQuotaByImageDaily(parseIntConfig(AdiConstant.SysConfigKey.QUOTA_BY_IMAGE_DAILY));
        }
        if (user.getQuotaByImageMonthly() == 0) {
            user.setQuotaByImageMonthly(parseIntConfig(AdiConstant.SysConfigKey.QUOTA_BY_IMAGE_MONTHLY));
        }
        String token = UuidUtil.createToken();
        String tokenKey = MessageFormat.format(USER_TOKEN, token);
        String jsonUser = JsonUtil.toJson(user);
//        log.info("jsonUser:{}", jsonUser);
        stringRedisTemplate.opsForValue().set(tokenKey, jsonUser, AdiConstant.USER_TOKEN_EXPIRE, TimeUnit.HOURS);
        String tokensKey = MessageFormat.format(USER_TOKENS, user.getId());
        stringRedisTemplate.opsForSet().add(tokensKey, token);
        stringRedisTemplate.expire(tokensKey, AdiConstant.USER_TOKEN_EXPIRE, TimeUnit.HOURS);
        return token;
    }

    /**
     * 发送激活链接|Send activation email
     *
     * @param email 用户邮箱|user email
     */
    public void sendActiveEmail(String email) {
        String activeCode = AesUtil.generateRandomKey();
        String activeCodeKey = MessageFormat.format(AUTH_ACTIVE_CODE, activeCode);
        stringRedisTemplate.opsForValue().set(activeCodeKey, email, AdiConstant.AUTH_ACTIVE_CODE_EXPIRE, TimeUnit.HOURS);
        String activeLink = adiProperties.getFrontendUrl() + "/#/active?code=" + activeCode;
        String subject = SpringUtil.getMessage("mail.welcomeSubject");
        String body = MessageFormat.format(SpringUtil.getMessage("mail.welcomeBody"), AdiConstant.AUTH_ACTIVE_CODE_EXPIRE, activeLink);
        adiMailSender.sendHtml(subject, body, email);
    }

    /**
     * 账号是否可用：存在、未软删、状态为 NORMAL
     * <p>
     * Whether the account is usable: exists, not soft-deleted, status NORMAL
     *
     * @param user 待判断的用户|the user to check
     * @return 是否可用|true if active
     */
    public boolean isActive(User user) {
        return null != user && !Boolean.TRUE.equals(user.getIsDeleted()) && UserStatusEnum.NORMAL == user.getUserStatus();
    }

    /**
     * 密码规则：6~24 个字符，仅用于「设置密码」入口，登录与重置密码不受此限
     * <p>
     * Password policy: 6–24 characters, enforced only at set-password entry points; login and recovery are exempt
     *
     * @param password 待校验密码|the password to check
     */
    public void assertPasswordPolicy(String password) {
        if (StringUtils.isBlank(password)) {
            throw new BaseException(A_PASSWORD_NOT_BLANK);
        }
        if (password.length() < 6) {
            throw new BaseException(A_PASSWORD_TOO_SHORT);
        }
        if (password.length() > 24) {
            throw new BaseException(A_PASSWORD_TOO_LONG);
        }
    }

    /**
     * 通过用户ID获取用户|Get user by user ID
     *
     * @param id 用户ID|user ID
     * @return 用户|user
     */
    @Cacheable(cacheNames = USER_INFO, condition = "#id>0", key = "#p0")
    public User getByUserId(Long id) {
        return ChainWrappers.lambdaQueryChain(baseMapper).eq(User::getId, id).one();
    }

    /**
     * 通过UUID获取用户|Get user by UUID
     *
     * @param uuid 用户UUID|user UUID
     * @return 用户|user
     */
    public User getByUuid(String uuid) {
        return ChainWrappers.lambdaQueryChain(baseMapper).eq(User::getUuid, uuid).one();
    }

    /**
     * 通过UUID获取用户，如果不存在则抛出异常|Get user by UUID or throw exception if not exist
     *
     * @param uuid 用户UUID|user UUID
     * @return 用户|user
     */
    public User getByUuidOrThrow(String uuid) {
        User user = this.getByUuid(uuid);
        if (null == user) {
            throw new BaseException(A_USER_NOT_EXIST);
        }
        return user;
    }

    /**
     * 搜索用户|Search users
     *
     * @param req         用户搜索请求|user search request
     * @param currentPage 当前页码|current page number
     * @param pageSize    每页大小|page size
     * @return 用户信息分页|page of user information
     */
    public Page<UserInfoDto> search(UserSearchReq req, Integer currentPage, Integer pageSize) {
        LambdaQueryWrapper<User> wrapper = new LambdaQueryWrapper<>();
        if (StringUtils.isNotBlank(req.getName())) {
            wrapper.like(User::getName, req.getName());
        }
        if (StringUtils.isNotBlank(req.getUuid())) {
            wrapper.eq(User::getUuid, req.getUuid());
        }
        if (StringUtils.isNotBlank(req.getEmail())) {
            wrapper.eq(User::getEmail, req.getEmail());
        }
        if (null != req.getUserStatus()) {
            wrapper.eq(User::getUserStatus, UserStatusEnum.getByValue(req.getUserStatus()));
        }
        if (null != req.getCreateTime() && req.getCreateTime().length == 2) {
            wrapper.between(User::getCreateTime, LocalDateTimeUtil.parse(req.getCreateTime()[0]), LocalDateTimeUtil.parse(req.getCreateTime()[1]));
        }
        if (null != req.getUpdateTime() && req.getUpdateTime().length == 2) {
            wrapper.between(User::getUpdateTime, LocalDateTimeUtil.parse(req.getUpdateTime()[0]), LocalDateTimeUtil.parse(req.getUpdateTime()[1]));
        }
        if (null != req.getIsAdmin()) {
            wrapper.eq(User::getIsAdmin, req.getIsAdmin());
        }
        wrapper.eq(User::getIsDeleted, false);
        wrapper.orderByDesc(User::getUpdateTime);
        Page<User> page = baseMapper.selectPage(new Page<>(currentPage, pageSize), wrapper);
        Page<UserInfoDto> result = new Page<>();
        return MPPageUtil.convertToPage(page, result, UserInfoDto.class);
    }

    /**
     * 添加用户|Add user
     *
     * @param addUserReq 添加用户请求|add user request
     * @return 用户信息|user information
     */
    public UserInfoDto addUser(UserAddReq addUserReq) {
        User user = this.lambdaQuery().eq(User::getIsDeleted, false).eq(User::getEmail, addUserReq.getEmail()).one();
        if (null != user) {
            throw new BaseException(A_USER_EXIST);
        }

        assertPasswordPolicy(addUserReq.getPassword());
        String hashed = BCrypt.hashpw(addUserReq.getPassword(), BCrypt.gensalt());
        String uuid = UuidUtil.createShort();
        User newOne = new User();
        if (StringUtils.isNotBlank(addUserReq.getName())) {
            newOne.setName(addUserReq.getName());
        } else {
            newOne.setName(StringUtils.substringBefore(addUserReq.getEmail(), "@"));
        }
        newOne.setUuid(uuid);
        newOne.setEmail(addUserReq.getEmail());
        newOne.setPassword(hashed);
        newOne.setUserStatus(UserStatusEnum.NORMAL);
        newOne.setActiveTime(LocalDateTime.now());
        // 设置配额字段
        if (addUserReq.getQuotaByTokenDaily() != null) {
            newOne.setQuotaByTokenDaily(addUserReq.getQuotaByTokenDaily());
        }
        if (addUserReq.getQuotaByTokenMonthly() != null) {
            newOne.setQuotaByTokenMonthly(addUserReq.getQuotaByTokenMonthly());
        }
        if (addUserReq.getQuotaByRequestDaily() != null) {
            newOne.setQuotaByRequestDaily(addUserReq.getQuotaByRequestDaily());
        }
        if (addUserReq.getQuotaByRequestMonthly() != null) {
            newOne.setQuotaByRequestMonthly(addUserReq.getQuotaByRequestMonthly());
        }
        if (addUserReq.getQuotaByImageDaily() != null) {
            newOne.setQuotaByImageDaily(addUserReq.getQuotaByImageDaily());
        }
        if (addUserReq.getQuotaByImageMonthly() != null) {
            newOne.setQuotaByImageMonthly(addUserReq.getQuotaByImageMonthly());
        }
        if (addUserReq.getIsAdmin() != null) {
            newOne.setIsAdmin(addUserReq.getIsAdmin());
        }
        baseMapper.insert(newOne);

        UserInfoDto result = new UserInfoDto();
        User newUser = this.getByUuid(uuid);
        BeanUtils.copyProperties(newUser, result);
        return result;
    }
}
