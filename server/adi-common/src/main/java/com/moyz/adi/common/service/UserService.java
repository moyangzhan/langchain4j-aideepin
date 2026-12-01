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

    @Value("${spring.application.name}")
    private String appName;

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
     * 通过邮箱找回密码|Forgot password by email
     *
     * @param email 邮箱|email
     */
    public void forgotPassword(String email) {
        User user = getByEmail(email);
        String code = UuidUtil.createToken();
        String key = MessageFormat.format(FIND_MY_PASSWORD, code);
        stringRedisTemplate.opsForValue().set(key, user.getId().toString(), 8, TimeUnit.HOURS);
        String resetLink = adiProperties.getBackendUrl() + "/auth/password/reset?code=" + code;
        String subject = SpringUtil.getMessage("mail.resetPasswordSubject");
        String body = MessageFormat.format(SpringUtil.getMessage("mail.resetPasswordBody"), AdiConstant.DEFAULT_PASSWORD, AdiConstant.AUTH_ACTIVE_CODE_EXPIRE, resetLink);
        adiMailSender.send(subject, body, email);
    }

    /**
     * 注册|Register
     *
     * @param email     邮箱|email
     * @param password  密码|password
     * @param captchaId 验证码ID|captcha ID
     * @param captcha   验证码|captcha
     */
    public void register(String email, String password, String captchaId, String captcha) {
        //验证码
        String captchaIdKey = MessageFormat.format(AUTH_REGISTER_CAPTCHA_ID, captchaId);
        String captchaInCache = stringRedisTemplate.opsForValue().get(captchaIdKey);
        if (StringUtils.isBlank(captchaInCache) || !captchaInCache.equalsIgnoreCase(captcha)) {
            throw new BaseException(A_LOGIN_CAPTCHA_ERROR);
        }
        stringRedisTemplate.delete(captchaIdKey);

        User user = ChainWrappers.lambdaQueryChain(baseMapper).eq(User::getIsDeleted, false).eq(User::getEmail, email).one();
        if (null != user && user.getUserStatus() == UserStatusEnum.NORMAL) {
            throw new BaseException(A_USER_EXIST);
        }
        if (null != user) {
            sendActiveEmail(email);
            return;
        }

//Send activation link
        //发送激活链接
        sendActiveEmail(email);

        String hashed = BCrypt.hashpw(password, BCrypt.gensalt());

//Create user
        //创建用户
        User newOne = new User();
        newOne.setName(StringUtils.substringBefore(email, "@"));
        newOne.setUuid(UuidUtil.createShort());
        newOne.setEmail(email);
        newOne.setPassword(hashed);
        newOne.setUserStatus(UserStatusEnum.WAIT_CONFIRM);
        baseMapper.insert(newOne);

        //Create default character
        characterService.createDefault(newOne.getId());
    }

    /**
     * 重置密码|Reset password
     *
     * @param code 重置密码code|reset password code
     */
    public void resetPassword(String code) {
        String key = MessageFormat.format(FIND_MY_PASSWORD, code);
        String userId = stringRedisTemplate.opsForValue().get(key);
        if (StringUtils.isBlank(userId)) {
            throw new BaseException(A_FIND_PASSWORD_CODE_ERROR);
        }
        revokeAllTokens(Long.parseLong(userId));
        User updateUser = new User();
        updateUser.setId(Long.parseLong(userId));
        updateUser.setPassword(BCrypt.hashpw(AdiConstant.DEFAULT_PASSWORD, BCrypt.gensalt()));
        baseMapper.updateById(updateUser);
        revokeAllTokens(Long.parseLong(userId));
        stringRedisTemplate.delete(key);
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
        String activeCodeKey = MessageFormat.format(AUTH_ACTIVE_CODE, activeCode);
        String email = stringRedisTemplate.opsForValue().get(activeCodeKey);
        if (StringUtils.isBlank(email)) {
            throw new BaseException(A_ACTIVE_CODE_INVALID);
        }

        User user = this.lambdaQuery().eq(User::getEmail, email).eq(User::getIsDeleted, false).oneOpt().orElse(null);
        if (null == user) {
            throw new BaseException(A_USER_NOT_EXIST);
        }

        stringRedisTemplate.delete(activeCodeKey);

        User updateUser = new User();
        updateUser.setId(user.getId());
        updateUser.setUserStatus(UserStatusEnum.NORMAL);
        updateUser.setActiveTime(LocalDateTime.now());
        baseMapper.updateById(updateUser);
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
        if (credentialsChanged) {
            revokeAllTokens(user.getId());
        }
        User editUser = new User();
        editUser.setId(user.getId());
        BeanUtils.copyProperties(userEditReq, editUser);
        if (passwordChanged) {
            String hashed = BCrypt.hashpw(userEditReq.getPassword(), BCrypt.gensalt());
            editUser.setPassword(hashed);
        } else {
            editUser.setPassword(null);
        }
        baseMapper.updateById(editUser);
        if (credentialsChanged) {
            revokeAllTokens(user.getId());
        }
    }

    /**
     * 登录|Login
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
     * 吊销用户的全部令牌|Revoke all tokens of the user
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
     * 吊销用户除指定令牌外的全部令牌|Revoke all tokens of the user except the given one
     * （keepToken 为空时退化为全部吊销，安全侧）|Degenerates to revoking everything when keepToken is absent (safe side)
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
     * 撤回单个令牌并把它从登记册移除|Revoke a single token and remove it from the registry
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
        String activeCode = UuidUtil.createToken();
        String activeCodeKey = MessageFormat.format(AUTH_ACTIVE_CODE, activeCode);
        stringRedisTemplate.opsForValue().set(activeCodeKey, email, AdiConstant.AUTH_ACTIVE_CODE_EXPIRE, TimeUnit.HOURS);
        String activeLink = adiProperties.getBackendUrl() + "/auth/active?code=" + activeCode;
        String subject = SpringUtil.getMessage("mail.welcomeSubject");
        String body = MessageFormat.format(SpringUtil.getMessage("mail.welcomeBody"), AdiConstant.AUTH_ACTIVE_CODE_EXPIRE, activeLink);
        adiMailSender.send(subject, body, email);
    }

    /**
     * 账号是否可用|Whether the account is active
     * 存在、未软删、状态为 NORMAL（待激活与冻结均不可用）|Exists, not soft-deleted, and NORMAL (WAIT_CONFIRM and FREEZE are not active)
     *
     * @param user 待判断的用户|the user to check
     * @return 是否可用|true if active
     */
    public boolean isActive(User user) {
        return null != user && !Boolean.TRUE.equals(user.getIsDeleted()) && UserStatusEnum.NORMAL == user.getUserStatus();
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
