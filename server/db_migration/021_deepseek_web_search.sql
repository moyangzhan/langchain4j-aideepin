-- ============================================================
-- DeepSeek web search support / DeepSeek 联网搜索支持
-- ============================================================
--
-- ------------------------ [EN] ------------------------
-- Purpose: enable the web search toggle for DeepSeek models now that the backend
-- declares the deepseek_web_search / deepseek_read_url tools on Chat Completions
-- Main changes:
--   Section 1: mark deepseek-flash (and its legacy name deepseek-v4-flash) as web-search capable
--
-- ------------------------ [CN] ------------------------
-- 变更目的：后端已在 Chat Completions 上声明 deepseek_web_search / deepseek_read_url 联网工具，
-- 为 DeepSeek 模型打开联网搜索开关
-- 本次主要改动：
--   Section 1: 将 deepseek-flash（含旧名 deepseek-v4-flash）标记为支持联网搜索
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
