package com.moyz.adi.common.cosntant;

public class RedisKeyConstant {

    private RedisKeyConstant() {
    }

    /**
     * 账号激活码的key
     */
    public static final String AUTH_ACTIVE_CODE = "auth:activeCode:{0}";

    /**
     * 注册时使用的验证码
     * 参数：验证码id
     * 值：验证码
     */
    public static final String AUTH_REGISTER_CAPTCHA_ID = "auth:register:captcha:{0}";

    /**
     * 登录时使用的验证码id缓存
     * 参数：验证码id
     * 值：验证码
     */
    public static final String AUTH_LOGIN_CAPTCHA_ID = "auth:login:captcha:{0}";

    /**
     * 注册验证码缓存
     * 参数：验证码
     * 值：1
     */
    public static final String AUTH_CAPTCHA = "auth:register:captcha:{0}";


    /**
     * 登录token
     * {0}:用户token
     * 值：json.format(user)
     */
    public static final String USER_TOKEN = "user:token:{0}";

    /**
     * 用户令牌登记册：同一用户多次登录产生的 token 集合（吊销用）
     * {0}:用户id
     * 值：令牌集合（SET），写入时须与 USER_TOKEN 快照同步并续期
     * <p>
     * Revocation index: the set of tokens a user has issued across logins
     * {0}: user id
     * Value: SET of tokens; write and refresh the TTL together with the USER_TOKEN snapshot
     */
    public static final String USER_TOKENS = "user:tokens:{0}";

    /**
     * 参数：游客的uuid
     * 值：json.format(guest)
     */
    public static final String GUEST_UUID = "guest:uuid:{0}";

    /**
     * 登录失败次数
     * 参数：用户邮箱
     * 值: 失效次数
     */
    public static final String LOGIN_FAIL_COUNT = "user:login:fail:{0}";

    /**
     * 用户是否请求ai中（已废弃，由 USER_ACTIVE_SSE_COUNT 替代）
     */
    @Deprecated
    public static final String USER_ASKING = "user:asking:{0}";

    /**
     * 用户活跃 SSE 连接计数（替代 USER_ASKING 的 0/1 锁）
     * 参数：用户id
     * 值: 当前并发 SSE 数量
     * <p>
     * Active SSE connection counter per user (replaces USER_ASKING 0/1 lock).
     * Parameter: user id. Value: current concurrent SSE count.
     * </p>
     */
    public static final String USER_ACTIVE_SSE_COUNT = "user:active-sse:{0}";

    /**
     * 用户是否画画中
     * 参数：用户id
     * 值: 1或者0
     */
    public static final String USER_DRAWING = "user:drawing:{0}";

    /**
     * 用户提问限流计数
     * 参数：用户id
     * 值: 当前时间窗口访问量
     */
    public static final String USER_REQUEST_TEXT_TIMES = "user:request-text:times:{0}";

    public static final String USER_REQUEST_IMAGE_TIMES = "user:request-image:times:{0}";

    /**
     * 用户信息缓存
     * 参数：用户id
     * 值: user object
     */
    public static final String USER_INFO = "user:info:";

    /**
     * 重置密码请求的确认码
     * 参数：随机数
     * 值: 用户id，确认重置时据此定位账号
     * <p>
     * Confirmation code of a password reset request
     * Parameter: the random code
     * Value: the user id used to locate the account when the reset is confirmed
     */
    public static final String FIND_MY_PASSWORD = "user:find:password:{0}";

    /**
     * 重置密码时生成的新密码明文（重发同内容邮件需要，仅确认前暂存 8 小时，确认后即写入用户表成为长期密码）
     * 参数：同 FIND_MY_PASSWORD 的随机数
     * 值: 新密码明文
     * <p>
     * Plaintext new password generated for a reset, kept for 8 hours only so a resend shows the same value —
     * once confirmed it is hashed into the user table and stays valid indefinitely
     * Parameter: the same random code as FIND_MY_PASSWORD
     * Value: the new password plaintext
     */
    public static final String USER_FIND_PASSWORD_TEMP = "user:find:password:temp:{0}";

    /**
     * 重置密码发起频率限制
     * 参数：邮箱
     * 值: 1 小时内的发起次数
     * <p>
     * Rate-limit counter for password reset requests.
     * Parameter: email.
     * Value: request count within the past hour
     */
    public static final String FIND_MY_PASSWORD_LIMIT = "user:find:password:limit:{0}";

    /**
     * 同一邮箱最新一次重置的 code（新请求使旧 code 立即失效）
     * 参数：邮箱
     * 值: 最新的 code
     * <p>
     * Latest reset code per email; a new request invalidates all previous codes
     * Parameter: email
     * Value: latest code
     */
    public static final String FIND_MY_PASSWORD_LATEST = "user:find:password:latest:{0}";

    /**
     * qa提问次数（每天）
     * 参数：用户id:日期yyyyMMdd
     * 值：提问数量
     */
    public static final String AQ_ASK_TIMES = "qa:ask:limit:{0}:{1}";

    /**
     * 知识库知识点生成数量
     * 值: 用户id
     */
    public static final String QA_ITEM_CREATE_LIMIT = "aq:item:create:{0}";

    /**
     * 信号(重新生成知识库统计数据)
     * 值:知识库uuid
     */
    public static final String KB_STATISTIC_RECALCULATE_SIGNAL = "kb:statistic:recalculate:signal";

    public static final String STATISTIC = "statistic";
    public static final String STATISTIC_USER = "user";
    public static final String STATISTIC_KNOWLEDGE_BASE = "kb";
    public static final String STATISTIC_TOKEN_COST = "token-cost";
    public static final String STATISTIC_CHARACTER = "character";
    public static final String STATISTIC_IMAGE_COST = "image-cost";

    public static final String TOKEN_USAGE_KEY = "token:usage:{0}";

    /**
     * 用户正在对文档进行索引
     * 值：用户id
     */
    public static final String USER_INDEXING = "user:indexing:{0}";

    /**
     * 用户评论并发限制
     * 值：用户id
     */
    public static final String DRAW_COMMENT_LIMIT_KEY = "user:draw:comment-submitting:{0}";

    public static final String WORKFLOW_KEY = "workflow";

    public static final String WORKFLOW_COMPONENTS = "workflow:components";

    public static final String WORKFLOW_COMPONENT_START_KEY = "workflow:component:start";

    public static final String WORKFLOW_COMPONENT_KEY = "workflow:component";

    public static final String WORKFLOW_COPY_DOING = "workflow:copy:doing:{0}";

    /**
     * 定时任务分布式锁（多实例防重复执行）| Distributed locks for scheduled jobs
     * (dedupe across instances; lock holder runs, others skip this firing)
     */
    public static final String LOCK_JOBS_HEALTH_CHECK = "lock:jobs:health-check";


    public static final String LOCK_JOBS_KB_STATISTIC = "lock:jobs:kb-statistic";

    public static final String LOCK_JOBS_INDEX_POLL = "lock:jobs:index-poll";

    public static final String LOCK_JOBS_WF_EXPIRE = "lock:jobs:wf-expire";

    public static final String LOCK_JOBS_FILE_GC = "lock:jobs:file-gc";

    /**
     * Credential decryption failure counter
     * Parameter: none
     * Value: failure count
     */
    public static final String CREDENTIAL_DECRYPT_FAIL_COUNT = "credential:decrypt:fail-count";

    /**
     * Credential-change detection lock
     * Parameter: none
     * Value: 1
     */
    public static final String CREDENTIAL_CHANGE_CHECKING = "credential:change:checking";

    /**
     * Credential-change detection result
     * Parameter: none
     * Value: JSON array of CredentialInvalidItem
     */
    public static final String CREDENTIAL_CHANGE_RESULT = "credential:change:result";

    /**
     * Pub/sub channel notifying other instances that a sys-config row changed.
     * Message body: config:<key>|<instanceUuid>
     */
    public static final String SYS_CONFIG_CHANGED_CHANNEL = "config:changed";
}
