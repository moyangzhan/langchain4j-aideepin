# System Architecture

> [← Developer Docs](index.md) · [简体中文](../../cn/dev/architecture.md)

## 1. System Overview

AIDeepIn is an AI application platform integrating chat, knowledge base (RAG), workflow orchestration and image generation — ready to use out of the box, with an open API for building intelligent business assistants.

```
┌─────────────────────────────────────────────────────────────────────────────┐
│                            User Layer                                       │
├──────────────────────────┬──────────────────────────────────────────────────┤
│   langchain4j-aideepin-web    │         langchain4j-aideepin-admin          │
│      (User Frontend Vue3)     │         (Admin Frontend Vue3)               │
│   • AI Chat / Drawing         │         • User Management                   │
│   • Knowledge Base Q&A        │         • Model Configuration               │
│   • Workflow Usage            │         • System Settings                   │
└──────────────────────────┴──────────────────────────────────────────────────┘
                                       │
                                       ▼
┌─────────────────────────────────────────────────────────────────────────────┐
│                      API Gateway Layer (Spring Boot)                        │
├──────────────────────────┬──────────────────────────────────────────────────┤
│        adi-chat               │              adi-admin                       │
│     (User API endpoints)      │         (Admin API endpoints)                │
└──────────────────────────┴──────────────────────────────────────────────────┘
                                       │
                                       ▼
┌─────────────────────────────────────────────────────────────────────────────┐
│                      Core Business Layer (adi-common)                       │
├──────────────┬──────────────┬──────────────┬──────────────┬─────────────────┤
│  Chat Service │  RAG Service │  Workflow    │ Image Gen    │  MCP Service    │
│               │              │  Engine      │ Service      │                 │
├──────────────┴──────────────┴──────────────┴──────────────┴─────────────────┤
│                    Model Service Layer (languagemodel)                      │
├─────────────┬─────────────┬─────────────┬─────────────┬────────────────────┤
│   OpenAI    │  DeepSeek   │  DashScope  │ SiliconFlow │     Ollama         │
└─────────────┴─────────────┴─────────────┴─────────────┴────────────────────┘
                                       │
                                       ▼
┌─────────────────────────────────────────────────────────────────────────────┐
│                         Data Storage Layer                                   │
├─────────────────────┬─────────────────────┬─────────────────────────────────┤
│   PostgreSQL        │       Redis         │       Neo4j (optional)          │
│   (pgvector+AGE)    │      (cache)         │       (graph database)         │
└─────────────────────┴─────────────────────┴─────────────────────────────────┘
```

### 1.1 Deployment Topologies

- **Single instance (default)**: works out of the box; file storage uses the instance's local disk (`local.*` config, default `/data/aideepin`).
- **Multiple instances (horizontal scaling)**: the application tier is stateless, so instances can sit behind a load balancer; **file storage must be switched to Aliyun OSS** (`FileOperatorContext` supports local-disk/OSS switching), otherwise the per-instance local disks are mutually invisible.

## 2. Business Modules

### 2.1 AI Chat

The core module of the system, supporting multi-turn conversations with AI.

**Chat Flow**:

```
User input (text/voice/image)
    ↓
Pre-processing (voice-to-text, quota validation)
    ↓
Context enhancement (short-term/long-term memory + linked knowledge base → RAG retrieval / linked MCP → tool calls)
    ↓
LLM generates answer (streaming output)
    ↓
Post-processing (TTS synthesis, token billing, save history)
```

**Core Capabilities**:
- Multi-model switching: Users can select different AI models in a conversation
- Multi-turn memory: Short-term memory (current session context) + Long-term memory (key information across sessions)
- Long-term memory, three channels: semantic memory (stable facts about the user) and episodic memory (timeline events) are recalled via vector search; instruction memory (behaviour rules the user teaches the character) has no vector layer and is injected into the prompt in full. All three keep their content in relational tables (`adi_character_memory_episodic` / `adi_character_memory_semantic` / `adi_character_memory_instruction`) as the single source of truth; the semantic/episodic vector tables are derived retrieval indexes joined by uuid
- Multimodal input: Text, images, voice
- TTS synthesis: Convert AI responses to speech output
- RAG-enhanced responses: When linked to a knowledge base, AI generates answers based on retrieved content
- MCP tool calling: External tools can be invoked during conversations (e.g. search engines, database queries)
- Multi-answer comparison: Multiple AI responses can be generated for the same question

### 2.2 Knowledge Base (RAG)

After importing documents into a knowledge base, AI chat can generate more accurate answers based on the knowledge base content.

**RAG Architecture**:

```
┌─────────────┐    ┌─────────────┐    ┌─────────────┐
│   Document  │ -> │   Document  │ -> │  Text       │
│   Upload    │    │   Parsing   │    │  Chunking   │
└─────────────┘    └─────────────┘    └─────────────┘
                                             │
                                             ▼
┌─────────────┐    ┌─────────────┐    ┌─────────────┐
│   Vector    │ <- │  Embedding  │ <- │  Text       │
│   Storage   │    │             │    │  Chunks     │
└─────────────┘    └─────────────┘    └─────────────┘
       │
       ▼
┌─────────────┐    ┌─────────────┐    ┌─────────────┐
│   User      │ -> │  Similarity │ -> │   Context   │
│   Question  │    │  Search     │    │  Building   │
└─────────────┘    └─────────────┘    └─────────────┘
                                             │
                                             ▼
                                      ┌─────────────┐
                                      │  LLM        │
                                      │  Generation │
                                      └─────────────┘
```

**Document Processing Flow**:

```
Upload documents (PDF/Word/TXT etc.)
    ↓
Parse document content, split into segments
    ↓
Index (optional: vector index, graph index, or both)
    ↓
User asks a question
    ↓
Retrieve relevant segments (vector similarity search / graph relationship query)
    ↓
Inject retrieved results into LLM prompt, generate answer
```

**Index Types**:
- **Vector Index**: Converts text to vectors and retrieves via semantic similarity. Storage is configured by `adi.vector-database`: `pgvector` (default) or `neo4j`
- **Graph Index**: Extracts entities and relationships from documents to build a knowledge graph. Storage is configured by `adi.graph-database`: `apache-age` (default) or `neo4j`
- **Hybrid Retrieval**: Uses both vector and graph retrieval with combined ranking

**Knowledge Base Configuration**:
- Public/Private: Public knowledge bases can be used by other users
- Retrieval parameters: Max recall count, minimum similarity threshold
- Chunking parameters: Document segment size, overlap length

### 2.3 Workflow

Build automated AI processing pipelines through visual orchestration of processing nodes.

**Node Types**:

| Node | Purpose |
|------|---------|
| Start Node | Workflow entry point, receives user input |
| Classification Node | Classifies input intent, determines the next branch |
| Knowledge Retrieval Node | Searches linked knowledge bases |
| LLM Answer Node | Calls an AI model to generate a response |
| HTTP Request Node | Calls an external API |
| Template Node | Generates structured output from a template |
| Switch/Conditional Node | Selects different branches based on conditions |
| Keyword Extraction Node | Extracts keywords from text |
| FAQ Extraction Node | Extracts Q&A pairs from text |
| Human Feedback Node | Pauses for human confirmation |
| Image Generation Node | Generates images |
| Email Node | Sends email |

> The table above is an architectural summary; the workflow canvas currently offers 17 node types — see the [User Guide · Apps & Workflows](../guide/workflow/workflow.md).

**Adding a node type**: a node type is a row in `adi_workflow_component` whose name is declared in `WfComponentNameEnum`, plus its runtime node class. Before shipping one, check the new node's `nodeConfig` for values that external users must not see: the public listing (`/workflow/public/search`) and copies made by users without access are produced through `WorkflowNodeService.withoutInaccessibleValues`, where a component name missing from the enum passes the config through untouched by default. If the node carries such values (credentials, private references), register a clearing case for it in that switch — otherwise anyone reading the public listing sees them.

**Workflow and Chat Relationship**: Workflows can internally search knowledge bases, call MCP tools and generate answers; users run workflows from the "Apps" page or trigger them via the open API.

### 2.4 MCP (Model Context Protocol)

MCP is a standardized protocol for integrating external tools, allowing AI to call external services during conversations.

**Supported transport types** (`transport_type`):
- Streamable HTTP
- Stdio (standard I/O)
- SSE (Server-Sent Events) — deprecated: superseded by Streamable HTTP in the MCP spec since 2025-03-26 and removed as a standalone transport in langchain4j; the `sse` type here connects through Streamable HTTP's compatibility mode and is kept only for legacy servers

**Supported install types** (`install_type` — how the MCP service is deployed):
- Docker container
- Local process
- Remote service
- WASM (WebAssembly)

**Usage**:
- Administrators configure MCP services and their parameters
- Users bind MCP services to characters
- AI automatically calls MCP tools as needed

**Parameter encryption**: values users fill in for an MCP service's custom parameters are stored encrypted when the parameter definition sets `require_encrypt` (see "Credential Encryption" below); values of unmarked parameters stay plaintext.

### 2.5 Image Generation

Generate images from text descriptions:

```
User enters description → Select image model → Generate image → Save to gallery
```

- Supports multiple image generation platforms (OpenAI, DashScope, SiliconFlow, etc.)
- Generated images can be set as public (with watermark) or private
- Supports likes and comments

## 3. Module Relationships

```
                              ┌──────────┐
                              │ User Web │
                              └────┬─────┘
                                   │ HTTP / SSE
                              ┌────▼─────┐
                              │ Backend  │
                              └────┬─────┘
                                   │
     ┌─────────┬─────────┬─────────┼─────────┬─────────┐
     │         │         │         │         │         │
┌────▼───┐┌───▼────┐┌───▼────┐┌──▼────┐┌───▼─────┐
│  Chat  ││ Image  ││Workflow││Knowledge││   MCP   │
│        ││Generation││      ││  Base  ││         │
└────┬───┘└───┬────┘└──┬────┘└───┬────┘└───┬─────┘
     │        │         │         │         │
     └────────┴────┬────┴─────────┴────┬────┘
                   │                   │
              ┌────▼────┐         ┌────▼────┐
              │LLM      │         │RAG      │
              │Services │         │Retrieval│
              │(multi-  │         │(vector+ │
              │platform)│         │graph)   │
              └─────────┘         └─────────┘
```

**Interaction Relationships**:
- **Character ↔ Knowledge Base**: Characters can link to knowledge bases (kb_ids) for RAG-enhanced responses
- **Character ↔ MCP**: Characters can bind MCP services (mcp_ids) and invoke external tools in conversations
- **Workflow ↔ Knowledge Base**: Workflow nodes can search knowledge bases
- **Workflow ↔ MCP**: The workflow's Agent node can call MCP services — the "Enable MCP tools" switch in its panel (default on) controls the mounting, and the available services are those enabled for the character the node references
- **Workflow ↔ Image Generation**: Workflows include image generation nodes
- **Workflow ↔ Character**: The workflow's Agent node can reference a character to generate answers

## 4. Users & Permissions

**User Model**:
- Regular users: Register via email, use system features
- Administrators: Manage system configuration, users, models, etc. via the admin panel

**Quota Controls**:
- Daily token usage limits
- Request rate limits
- Image generation quantity limits

**Privacy Controls**:
- Knowledge bases, workflows, and images can all be set as public or private
- Public content can be viewed and used by other users

## 5. Admin Features

| Feature | Description |
|---------|-------------|
| Dashboard | System overview and monitoring |
| User Management | Create, edit users, set quotas |
| Character Management | Manage all users' characters and preset characters |
| Knowledge Base Management | View and manage all knowledge bases |
| Model Management | Configure model platforms and AI models |
| MCP Management | Configure MCP services |
| Workflow Management | Manage workflow components |
| System Settings | Storage config, TTS/ASR config, quota config, rate limiting |
| System Log | Startup and shutdown records, credential re-encryption and system config change records (`adi_sys_log`) |

## 6. Credential Encryption

Credentials stored in the database are encrypted with the `enc:v1:` prefix by `CredentialCipher` at the service layer (no MyBatis TypeHandler). The key comes from the environment variable `ADI_ENCRYPT_AES_KEY` (`adi.encrypt.aes-key` in `application.yml`) and must be exactly 16 bytes; blank values, placeholders and wrong lengths are rejected at startup.

**Encrypted data**:

| Data | Location | Mechanism |
|------|----------|-----------|
| Model platform API keys | `adi_model_platform.api_key` | Column-level, encrypted/decrypted in `ModelPlatformService` on read and write |
| Aliyun OSS credentials | the `storage_location_ali_oss` row of `adi_sys_config` | Row-level, by row name, handled at the `SysConfigService` entry points |
| Google search key | the `google_setting` row of `adi_sys_config` | Same as above |
| Workflow mail node password | `workflow_node.node_config` | New writes carry the prefix, historical bare ciphertext is handled by the v0 attempt of `decrypt`; encrypted/decrypted in `WorkflowNodeService` |
| External API keys (character / knowledge base / workflow / user-level) | the `api_key` column of their own tables | Column-level, encrypted and decrypted via `ExtApiService`; new writes carry the `enc:v1:` prefix, legacy bare ciphertext is tolerated by the `decrypt` full route, and external-call validation looks the row up by `api_key_hash` (SHA-256 of the plaintext key), then decrypts and compares plaintexts, covering both legacy bare and prefixed forms. Rows written before that column existed are backfilled by the upgrade runner on startup with `ADI_UPGRADE_API_KEY_HASH_BACKFILL=true` once from the decrypted plaintext; until backfill completes, such keys fail validation |
| MCP parameters (user-level) | `adi_user_mcp.mcp_customized_params` | Field-level, bare `AesUtil` ciphertext without a prefix, going by the `encrypted` boolean |
| MCP preset parameters | `adi_mcp.preset_params` | Field-level, admin-saved parameters encrypted with `AesUtil` when `require_encrypt` is set, going by the `encrypted` boolean |

**Field-level convention for MCP parameters**: `adi_user_mcp.mcp_customized_params` is a jsonb array where only `value` is encrypted while `name` and the `encrypted` flag stay plaintext; whether a value is encrypted is decided by `require_encrypt` on the parameter definition (definitions are admin-only), and "is it ciphertext" is answered by the `encrypted` boolean, not by a prefix.

**Boundary**:

- **Write points**: encryption happens at each surface's service-layer save entry — anything written through code is encrypted, and writing SQL directly is the only way around it —
  - platform keys, OSS credentials and the Google search key are encrypted at the save entries of `ModelPlatformService`/`SysConfigService` (the admin console is their current caller); values written directly by SQL stay plaintext and are encrypted once re-saved in the admin console;
  - external API keys, MCP parameters and the workflow mail node password are already encrypted when the user saves, without the admin console.
- **Pre-existing plaintext**: plaintext already in the database before the upgrade (including MCP parameters without `require_encrypt`) stays plaintext and keeps working.
- **Read rule**: decryption routes by surface. The mail node password's stored values are normally ciphertext, going through `decrypt` (forced decryption): prefixed values decrypt as v1, unprefixed values are tried as v0 (bare AesUtil) and treated as plaintext when that fails; platform keys and sys_config hold plaintext whenever unprefixed, going through `decryptIfPrefixed`: only prefix-carrying values are decrypted, anything else is returned as-is; MCP parameters are the exception, going by the `encrypted` boolean. Historical values need no migration. Future versions (enc:v2 and beyond) add a switch case in `decrypt` (the default branch is the legacy v0 route); the version prefix is matched as `enc:v\d+:`, so `encryptIfNeeded` and `decryptIfPrefixed` need no per-version change.
- **For new code**: reading or writing platform keys must go through the encryption entry points of `ModelPlatformService` — `addOne`/`edit` for create and update, the generic `save()` does not encrypt — and must not touch the mapper directly.

**Degradation on decryption failure**: after the AES key changes, values encrypted with the old key fail to decrypt. Read paths do not throw and startup does not fail; they degrade loudly instead:

- **Model platform keys**: the key is blanked and the row gets a transient `credentialDecryptFailed` flag (the stored value stays untouched); the platform counts as unavailable and an ERROR log names the cause and the fix;
- **The two sys_config rows**: the value is blanked plus an ERROR log, degrading OSS storage and Google search (a missing or blank OSS config row skips client initialization instead of throwing);
- **A remote embedding platform** with an unusable key stops the boot with an actionable error: restore the previous key to boot, run the re-encryption in the admin console, then switch the key again;
- **Signaling**: the admin console shows the decryption-failure inventory at the top of the content area (`GET /admin/credential/invalid`, reading the Redis-cached probe result, covering six surfaces: model platform keys, the two sys_config rows, mail node passwords, MCP preset parameters, user MCP parameters and the four external API key tables), and the platform list marks the key column three ways (Configured / Not Configured / Decrypt Failed), and the OSS section of the storage settings page shows a refill-or-reencrypt hint when its value fails to decrypt; the user side shows a plain-language notice ("The system encryption configuration may have changed and some features are temporarily unavailable. Please contact your administrator.") driven by the logged-in endpoint `GET /sys/config/credential-abnormal` (a boolean, no detail, same cache); OSS operations raise `C_OSS_UNAVAILABLE` when OSS is unavailable (not configured, misconfigured, or the call fails), with user-facing copy pointing at the administrator.
- **Credential-change detection trigger**: nothing is probed at startup, on ordinary reads, or on credential saves; every failed credential decryption increments the global Redis counter `credential:decrypt:fail-count` (1-day TTL), and reaching 3 clears the counter and triggers one full-surface detection — the `credential:change:checking` lock (5-minute TTL) ensures a single node runs it, and the result is cached in `credential:change:result` (1-day TTL). The status endpoints only read that cache and return an empty list when it is absent; a finished re-encryption clears the counter and re-probes once immediately.

**Credential re-encryption**: the System Settings → Credential Re-encryption page re-encrypts stored ciphertext of six surfaces (platform keys, the two sys_config rows, mail node passwords, MCP preset and user parameters, the four external API key columns) from the previous key to the active one (`POST /admin/credential/reencrypt`). Row by row, a value is rewritten only when it decrypts under the old key and skipped otherwise, so the sweep is idempotent and safe to re-run; re-encryption does not protect backups taken before it. Recommended order: change the key on the deployment side, restart (boot always succeeds; items not yet re-encrypted degrade), enter the previous key on the re-encryption page, restart. The re-encryption rewrites external API keys into the prefixed form (legacy bare ciphertext is converted along the way). Each re-encryption appends a row to the system log table `adi_sys_log` (scene `credential_reencrypt`, remark carries the per-surface counts); sys_config edits and other system-level operations are recorded there too, with before/after holding the stored values (ciphertext for encrypted rows). Each instance also writes one `server_startup` row on boot and one `server_shutdown` row on graceful shutdown (remark holds the instance IP, port and instance uuid; the startup row also carries the startup duration), viewable on the admin console System Log page.

---

Previous: [Developer Docs contents](index.md) · Next: [Model Platform Integration Guide](model-platform-integration.md)
