# 升级

> [← 部署](index.md) · [English](../../en/deployment/upgrade.md)

升级面向有开发经验的部署人员，是一个由你统筹的原子过程：需要在同一个维护窗口内完成「数据库迁移 SQL → 服务端 → 前端」三者的替换，任何新旧混搭的中间态都可能出错——例如新后端的接口变更会让旧前端解析失败，重命名数据表的迁移脚本一旦执行，旧后端的查询会立刻报错。

## 1. 确定当前版本与目标版本

- 当前已部署的版本决定迁移起点：所有编号不大于当前版本的增量脚本（`NNN_*.sql`）都已执行过
- 需要执行的迁移脚本 = 两个版本之间新增的增量脚本：

  ```bash
  git diff --name-only <当前版本>..<目标版本> -- server/db_migration
  ```
- 迁移脚本位于 [server/db_migration](https://github.com/moyangzhan/langchain4j-aideepin/tree/main/server/db_migration)，命名规范与执行方式见该目录 [README](https://github.com/moyangzhan/langchain4j-aideepin/blob/main/server/db_migration/README.zh-CN.md)

## 2. 升级前准备

1. 备份数据库——用于灾难恢复（升级失败或数据损坏时重建）：

   ```bash
   pg_dump -h <host> -U <user> -d aideepin -F c -f aideepin_backup_$(date +%Y%m%d).dump
   ```

2. Docker 部署建议同时更新 `.env` 中的 `IMAGE_VERSION`：镜像按该值打标签，逐版本递增可保留旧版本镜像
3. 裸机部署确认 JDK 已升级到 21+：自本版本起服务端按 Java 21 编译，构建与运行均需 JDK 21+，旧 JDK 无法启动新 JAR（Docker 部署的镜像自带 JRE 21，不受影响）
4. **检查 AES Key（自 v3.35.0 起）**：若 `.env` 中的 `ADI_ENCRYPT_AES_KEY` 还是模板占位值 `your-16-char-key`，或裸机部署从未设置该变量、仍在用 `application.yml` 内置的默认 Key（`Ap9da0CopbjiKGc1`），必须先改为自己的 16 位 Key 再升级——新版本会拒绝这两类占位值启动。升级后如管理端顶部出现「凭据解密失败」提示（说明此前有数据是用旧 Key 加密的），到「系统设置 → 凭据重加密」输入旧 Key 一键恢复
5. **仅 neo4j 向量库（从 v3.30.0 之前的版本升级，即分段重构、013_segment_refactor.sql 之前）**：启用一次性开关 `adi.upgrade.segment-neo4j-backfill: true`（docker 部署：将 `.env` 末尾升级专用区块中的 `ADI_UPGRADE_SEGMENT_NEO4J_BACKFILL` 设为 true；裸机部署：设置环境变量 `ADI_UPGRADE_SEGMENT_NEO4J_BACKFILL=true`（优先于配置文件，也是检出目标版本前唯一可行的方式），检出后再将 `application-backfill.yml` 中对应开关改为 true 并重新构建），启动时会把仍存在 neo4j 向量节点里的分段内容回填进 `adi_document_segment` 表——SQL 迁移够不到 neo4j 数据。开关默认关闭；新装部署和 pgvector 部署无需启用。跨多次重启保留开关，直到某次启动不再输出任何 `Segment neo4j backfill for kb ...` 日志（已回填完的知识库不会再输出），再将开关设回 false；最终可在 neo4j 执行 `MATCH (n) WHERE n.text IS NOT NULL AND n.text <> '' RETURN count(n)` 验证返回 0
6. **使用了外部 API Key 的部署（仅从 v3.34.0 及更早版本升级到 v3.35.0+ 时）**：升级前必须启用一次性开关 `adi.upgrade.api-key-hash-backfill: true`（docker 部署：将 `.env` 末尾升级专用区块中的 `ADI_UPGRADE_API_KEY_HASH_BACKFILL` 设为 true；裸机部署：设置环境变量 `ADI_UPGRADE_API_KEY_HASH_BACKFILL=true`（优先于配置文件，也是检出目标版本前唯一可行的方式），检出后再将 `application-backfill.yml` 中对应开关改为 true 并重新构建）——启动时为已有 Key 回填 `api_key_hash` 列（明文 Key 的 SHA-256），取自解密后的明文（SQL 无法完成，AES Key 不会进入 SQL 脚本）；回填完成后外部 Key 才能通过验证，未回填的存量 Key 一律验证失败。开关默认关闭；没有外部 API Key 的部署无需启用。跨重启保留开关，直到启动日志报告回填 0 行后设回 false

## 3. 执行升级

在维护窗口内按序完成，期间服务不可用：

1. **停止服务**。一键部署在根目录 `docker/` 执行 `docker compose down`；Docker 独立部署在各子项目 `docker/` 内执行；裸机部署停止后端进程
2. **执行数据库迁移**：从当前版本对应的编号之后，按编号顺序执行所有增量迁移脚本（见 db_migration README）
3. **更新代码到目标版本**：`git checkout <tag 或 commit>`
4. **重新构建并启动**：
   - 一键部署：根目录 `docker/` 内 `docker compose up -d --build`
   - Docker 独立部署：各子项目 `docker/` 内 `docker compose up -d --build`
   - 裸机部署：`mvn clean package -Dmaven.test.skip=true` 后替换 JAR 并启动（见[裸机部署](bare-metal.md)）
5. **验证**：登录用户端与管理端，检查核心功能（对话、知识库、工作流）正常

## 4. 关于回退

**本项目不支持数据库回退**：迁移脚本只包含前进方向，没有回滚脚本，已执行的迁移无法撤销；数据库结构也不会随服务端回退。「旧版本服务端/前端 + 已迁移的数据库」的任何组合都不受支持——即使迁移看起来只是新增，也可能修改旧版本依赖的数据。因此：

- 升级前先在测试环境完整演练，确认目标版本可用后再操作生产环境
- 升级前的数据库备份用于灾难恢复（重建数据库、找回数据），不是版本回退手段；用它回到升级前状态会丢失升级后产生的全部数据，属自担风险的手工操作

---

上一篇：[裸机部署](bare-metal.md)
