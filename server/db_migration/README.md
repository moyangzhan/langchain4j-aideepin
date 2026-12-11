## Database Initialization

> **[🇨🇳 中文文档](README.zh-CN.md)** | English

### 1. Install PostgreSQL

For Ubuntu users, first add the PGDG repository (see [postgresql.org/download/linux/ubuntu](https://www.postgresql.org/download/linux/ubuntu/)), then install PostgreSQL and the required extensions:

```bash
sudo apt install -y \
  postgresql-16 \
  postgresql-16-pgvector \
  postgresql-16-age
```

> **Note**: Install extensions as needed. Skip any if using neo4j instead.
>
> * pgvector: https://github.com/pgvector/pgvector (vector database, or use neo4j)
> * Apache AGE: https://github.com/apache/age (graph database, or use neo4j)

### 2. Enable Extensions

> Run only for extensions you installed.

```sql
CREATE EXTENSION IF NOT EXISTS vector;
CREATE EXTENSION IF NOT EXISTS age;
```

### 3. Create Database

```sql
CREATE DATABASE aideepin;
```

### 4. Execute SQL Files

File naming convention:
* `all_*.sql` — Complete snapshot for fresh installations
* `NNN_*.sql` — Incremental migrations for upgrades

**Fresh Install:**

1. Run `all_ddl.sql` to create all tables, triggers, and comments
2. Run `all_dml.sql` to populate core data (admin account, system config, model platforms, AI models)
3. Choose one file for localized preset data (character presets, workflow components, MCP servers):
   * `all_dml_en.sql` — English
   * `all_dml_cn.sql` — Chinese

**Upgrading from Previous Versions:**

These instructions assume you have development experience and can:

* Access the server via command line and run SQL commands (psql or a database client)
* Perform the upgrade atomically: complete "migration SQL → backend → frontend" replacement in one maintenance window

Begin with the migration after your current version and run all subsequent `NNN_*.sql` files in order. Skip the `all_*` files.

For the complete procedure, see [Deployment: Upgrade](../../docs/en/deployment/upgrade.md).

> **Note**: DDL scripts default to the `public` schema. Adjust as needed for your setup.
