-- ============================================================
-- Credential encryption support / 凭据加密入库支持
-- ============================================================
--
-- ------------------------ [EN] ------------------------
-- Purpose:
--   * widen adi_model_platform.api_key so encrypted values (prefix "enc:v1:") fit
--   * add the system log table for system-level events and instance startups
--   * align the 013 graph provenance string columns with the not-null empty-default convention
-- Main changes:
--   Section 1: widen api_key from varchar(100) to varchar(500)
--   Section 2: create adi_sys_log
--   Section 3: add api_key_hash lookup column to the four external API key tables
--   Section 4: make the graph provenance string columns not null with an empty default
--
-- ------------------------ [CN] ------------------------
-- 变更目的：
--   * 加宽 adi_model_platform.api_key 以容纳密文（带 "enc:v1:" 前缀）
--   * 新建系统日志表用于记录系统级事件与实例启动
--   * 将图谱溯源表的字符串列统一为 not null default ''
-- 本次主要改动：
--   Section 1: api_key 从 varchar(100) 加宽到 varchar(500)
--   Section 2: 新建 adi_sys_log
--   Section 3: 四张外部 API Key 表加 api_key_hash 查询列
--   Section 4: 图谱溯源表字符串列改为 not null default ''
--
-- ============================================================


-- ============================================================
-- Section 1: widen api_key / 加宽 api_key
--
-- ------------------------ [EN] ------------------------
-- * Ciphertext is the Base64 of AES-CBC output plus the 7-character "enc:v1:" prefix;
--   a plaintext key longer than 63 characters no longer fits in varchar(100) once encrypted.
-- * Run before starting the new server version; the upgrade is stop-the-world.
--   Do not mix old and new instances.
-- * The deprecated secret_key column is NOT dropped here: the code no longer maps it,
--   so upgraded databases keep the column unused,
--   while fresh installs (all_ddl.sql) never create it.
--
-- ------------------------ [CN] ------------------------
-- * 密文是 AES-CBC 输出的 Base64 再加 7 个字符的 "enc:v1:" 前缀；
--   超过 63 个字符的明文 Key 加密后装不进 varchar(100)。
-- * 必须在启动新版本服务端之前执行；本次升级需停机，新旧实例不能混跑。
-- * 废弃的 secret_key 列不在此删除：代码已不再映射它，升级后的旧库保留该列（闲置），
--   新装库（all_ddl.sql）从一开始就没有这一列。
--
-- ============================================================

ALTER TABLE adi_model_platform ALTER COLUMN api_key TYPE varchar(500);

-- ============================================================
-- Section 2: create the system log table / 新建系统日志表
--
-- ------------------------ [EN] ------------------------
-- Append-only log of system-level events (credential re-encryption, sys_config edits,
-- and one startup row per instance whose ip and startup duration go to remark):
-- * before_value/after_value store the values as they are stored in the database:
--   encrypted rows are logged as ciphertext, plaintext rows stay readable.
-- * Rows are never updated or deleted by the application.
--
-- ------------------------ [CN] ------------------------
-- 系统级事件（凭据重加密、sys_config 编辑，以及每个实例一行启动记录，ip 与启动耗时写入 remark）
-- 的追加写日志：
-- * before_value/after_value 存数据库层的值：加密行记录的是密文，明文行保持可读。
-- * 应用不更新、不删除日志行。
--
-- ============================================================

CREATE TABLE adi_sys_log
(
    id           bigserial primary key,
    user_id      bigint        default 0                 not null,
    scene        varchar(64)   default ''  not null,
    before_value text          default ''                not null,
    after_value  text          default ''                not null,
    remark       text          default ''                not null,
    duration     int           default 0                 not null,
    create_time  timestamp     default CURRENT_TIMESTAMP not null,
    update_time  timestamp     default CURRENT_TIMESTAMP not null,
    is_deleted   boolean       default false             not null
);

COMMENT ON TABLE adi_sys_log IS 'Append-only log of system-level events (server startup and shutdown, credential re-encryption, sys_config edits)';
COMMENT ON COLUMN adi_sys_log.user_id IS 'Operator; -1 = system-initiated, 0 = unspecified (column default)';
COMMENT ON COLUMN adi_sys_log.scene IS 'Event scene key, e.g. server_startup, credential_reencrypt or sys_config:storage_location_ali_oss';
COMMENT ON COLUMN adi_sys_log.before_value IS 'Stored value before the change (encrypted rows log ciphertext); empty string when not applicable, e.g. a bulk re-encryption logs counts in remark instead';
COMMENT ON COLUMN adi_sys_log.after_value IS 'Stored value after the change (encrypted rows log ciphertext); empty string when not applicable';
COMMENT ON COLUMN adi_sys_log.remark IS 'Free-text summary, e.g. the instance ip, port and uuid of a server_startup row or the per-surface counts of a credential re-encryption';
COMMENT ON COLUMN adi_sys_log.duration IS 'Operation duration in ms';

CREATE TRIGGER trigger_sys_log_update_time
    BEFORE UPDATE
    ON adi_sys_log
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();

-- ============================================================
-- Section 3: api_key_hash lookup column
--
-- ------------------------ [EN] ------------------------
-- Adds api_key_hash to the four external API key tables:
-- * api_key_hash: lowercase hex SHA-256 of the plaintext key, for exact-match lookups.
-- * Each table gets an index on api_key_hash so the lookup does not scan the table.
-- * External-call validation looks the row up by api_key_hash,
--   then confirms with full-route decryption and a constant-time comparison.
-- * Rows written before this column default to empty;
--   credential re-encryption rewrites only the ciphertext and keeps api_key_hash unchanged.
-- * The api_key_hash column is backfilled by the upgrade runner
--   (set the env var ADI_UPGRADE_API_KEY_HASH_BACKFILL=true at server startup);
--   backfill must complete before external keys validate.
--
-- ------------------------ [CN] ------------------------
-- 给四张外部 API Key 表加 api_key_hash 一列：
-- * api_key_hash：明文 Key 的 SHA-256 小写十六进制，用于验证时等值查找。
-- * 每张表在该列上建索引，使查找不走全表扫描。
-- * 外部调用验证按 api_key_hash 等值命中行，再用全路由解密与恒定时间比对确认。
-- * 在这一列加入之前写入的存量行为空；凭据重加密只重写密文，该列保持原值。
-- * api_key_hash 这一列由升级 runner 回填（服务启动时设置环境变量 ADI_UPGRADE_API_KEY_HASH_BACKFILL=true 即可）；
--   回填完成后外部 Key 才能通过验证。
--
-- ============================================================

ALTER TABLE adi_character ADD COLUMN api_key_hash varchar(64) default '' not null;
ALTER TABLE adi_knowledge_base ADD COLUMN api_key_hash varchar(64) default '' not null;
ALTER TABLE adi_workflow ADD COLUMN api_key_hash varchar(64) default '' not null;
ALTER TABLE adi_user_ext_api_key ADD COLUMN api_key_hash varchar(64) default '' not null;

COMMENT ON COLUMN adi_character.api_key_hash IS 'SHA-256 hex of the plaintext API key, for exact-match validation lookups';
COMMENT ON COLUMN adi_knowledge_base.api_key_hash IS 'SHA-256 hex of the plaintext API key, for exact-match validation lookups';
COMMENT ON COLUMN adi_workflow.api_key_hash IS 'SHA-256 hex of the plaintext API key, for exact-match validation lookups';
COMMENT ON COLUMN adi_user_ext_api_key.api_key_hash IS 'SHA-256 hex of the plaintext API key, for exact-match validation lookups';

CREATE INDEX idx_character_api_key_hash ON adi_character (api_key_hash);
CREATE INDEX idx_knowledge_base_api_key_hash ON adi_knowledge_base (api_key_hash);
CREATE INDEX idx_workflow_api_key_hash ON adi_workflow (api_key_hash);
CREATE INDEX idx_user_ext_api_key_hash ON adi_user_ext_api_key (api_key_hash);

-- ============================================================
-- Section 4: graph provenance string columns / 图谱溯源表字符串列
--
-- ------------------------ [EN] ------------------------
-- Aligns three columns of the 013 graph provenance ledger with the project's
-- string-column convention (not null default ''):
-- * adi_document_graph_vertex.entity_type (varchar(64))
-- * adi_document_graph_vertex.description (text)
-- * adi_document_graph_edge.description (text)
-- Existing NULL rows are backfilled to '' before NOT NULL is applied.
-- Idempotent: safe to re-run.
--
-- ------------------------ [CN] ------------------------
-- 将 013 图谱溯源账本中遗留的三个可空字符串列对齐项目规范（not null default ''）：
-- * adi_document_graph_vertex.entity_type（varchar(64)）
-- * adi_document_graph_vertex.description（text）
-- * adi_document_graph_edge.description（text）
-- 存量 NULL 先行回填为空串，再加 NOT NULL 约束。
-- 幂等：可重复执行。
--
-- ============================================================

UPDATE adi_document_graph_vertex SET entity_type = '' WHERE entity_type IS NULL;
UPDATE adi_document_graph_vertex SET description = '' WHERE description IS NULL;
UPDATE adi_document_graph_edge SET description = '' WHERE description IS NULL;

ALTER TABLE adi_document_graph_vertex
    ALTER COLUMN entity_type SET DEFAULT '',
    ALTER COLUMN entity_type SET NOT NULL,
    ALTER COLUMN description SET DEFAULT '',
    ALTER COLUMN description SET NOT NULL;

ALTER TABLE adi_document_graph_edge
    ALTER COLUMN description SET DEFAULT '',
    ALTER COLUMN description SET NOT NULL;

COMMENT ON COLUMN adi_document_graph_vertex.entity_type IS 'Entity type label from extraction (first-write wins, implicit endpoints empty string). Reserved for the future community-summary feature';
