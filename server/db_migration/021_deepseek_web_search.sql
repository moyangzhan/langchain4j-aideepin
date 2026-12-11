-- ============================================================
-- DeepSeek web search support and workflow component config
-- DeepSeek 联网搜索支持与工作流组件 component_config 列
-- ============================================================
--
-- ------------------------ [EN] ------------------------
-- Purpose: enable the web search toggle for DeepSeek models now that the backend
-- declares the deepseek_web_search / deepseek_read_url tools on Chat Completions,
-- and give workflow components a component_config column for per-component settings
-- Main changes:
--   Section 1: mark deepseek-flash (and its legacy name deepseek-v4-flash) as web-search capable
--   Section 2: add the component_config column (jsonb) to adi_workflow_component
--
-- ------------------------ [CN] ------------------------
-- 变更目的：后端已在 Chat Completions 上声明 deepseek_web_search / deepseek_read_url 联网工具，
-- 为 DeepSeek 模型打开联网搜索开关；并为工作流组件增加 component_config 列以承载各组件的配置
-- 本次主要改动：
--   Section 1: 将 deepseek-flash（含旧名 deepseek-v4-flash）标记为支持联网搜索
--   Section 2: 为 adi_workflow_component 增加 component_config 列（jsonb）
--
-- ============================================================


-- ============================================================
-- Section 1: mark DeepSeek models as web-search capable / 标记 DeepSeek 模型支持联网搜索
--
-- ------------------------ [EN] ------------------------
-- Idempotent UPDATE. Rows added by 002 (deepseek-v4-flash) and the current
-- baseline (deepseek-flash) are both covered, so either upgrade path is handled.
-- Models added manually on the deepseek platform (e.g. deepseek-v4-pro) keep
-- is_support_web_search = false; admins can enable the toggle in admin-web.
--
-- ------------------------ [CN] ------------------------
-- 幂等 UPDATE。同时覆盖 002 迁移插入的 deepseek-v4-flash 与当前基线的 deepseek-flash，
-- 两条升级路径都能命中。
-- 用户在 deepseek 平台手动添加的模型（如 deepseek-v4-pro）保持默认关闭，
-- 管理员可在管理端按需打开。
-- ============================================================

UPDATE adi_ai_model SET is_support_web_search = true WHERE name IN ('deepseek-flash', 'deepseek-v4-flash');


-- ============================================================
-- Section 2: component_config column on workflow components / 工作流组件增加 component_config 列
--
-- ------------------------ [EN] ------------------------
-- Idempotent DDL. component_config holds per-component settings as a JSON object; the HTTP
-- request component keeps its access control there (acl_* keys, administrators only).
-- Existing rows get '{}' and use the built-in defaults until an administrator saves them.
--
-- ------------------------ [CN] ------------------------
-- 幂等 DDL。component_config 以 JSON 对象保存各组件的配置；HTTP 请求组件的访问控制
-- （acl_* 键）存放在这里，仅管理员可编辑。
-- 已有行填入 '{}'，管理员保存之前使用代码内置的默认值。
-- ============================================================

ALTER TABLE adi_workflow_component ADD COLUMN IF NOT EXISTS component_config jsonb DEFAULT '{}' NOT NULL;
COMMENT ON COLUMN adi_workflow_component.component_config IS '组件配置（JSON 对象） | Per-component settings (JSON object)';
