# Admin Console

> [← User Guide](../index.md) · [简体中文](../../../cn/guide/admin/admin.md)

The admin console (admin-web) is for system administrators, deployed separately from the user web; sign in with an admin account. Twenty pages across eleven top-level menus: dashboard, users, model platforms, models, characters, preset characters, knowledge bases, MCP, workflow orchestration (components + flows), token monitoring, system settings (storage / ASR / TTS / quota / rate limits / credential re-encryption), file cleanup (file list / cleanup settings), and system log.

## Dashboard

Six stat cards: **new users, new knowledge bases, new documents, characters, token consumption, image consumption** — each showing the daily delta plus total / monthly consumption.

## User Management

Search filters: name, status (pending activation / normal / disabled), created/updated time, admin flag.

Table: id, uuid, name, email, avatar, status, activation time, admin flag, etc.

**New user** form fields:

| Field | Description |
|---|---|
| Name (required), password | Create the account |
| Daily / monthly token quota | Token consumption caps |
| Daily / monthly request quota | LLM request caps |
| Daily / monthly image quota | Image generation caps |

Row actions: **Edit**, **Disable / Enable** (disable freezes login). When activation emails go missing, set the user's status to normal to **activate on behalf**.

## Model Platforms & Models

The admin's most-used feature — "empty model list" or "model unavailable" for users is usually solved here.

### Platform Configuration

Table: name, title, base URL, API Key (configured / not), Secret Key, proxy flag, OpenAI-compatible flag.

New / edit fields:

| Field | In-app hint (translated) |
|---|---|
| Name / title (required), base URL, API key, secret key | Platform basics; built-in options: Openai, Lingji, Qianfan, Ollama, DeepSeek, SiliconFlow |
| Enable proxy | Form note: "Detailed proxy configuration lives in the project's configuration files" |
| OpenAI API compatible | Form note: "OpenAI-API-compatible platforms need no extra code adaptation" — chat-type models integrate with zero code |

> [!WARNING]
> Deleting a platform confirms "cannot be recovered and may affect model calls…"; built-in default platforms cannot be deleted.

### Model Management

Toolbar: new, **Refresh status** (full health probe, "Health probe triggered").

Table: name, title, type, platform, enabled, **health** (🟢 normal / 🔴 abnormal / disabled), free flag, context window, max input/output tokens, etc.

Key form fields:

| Field | Description |
|---|---|
| Type (required) | Text / image / embedding / rerank / TTS / ASR |
| Platform (required) | Dropdown from platform configuration |
| Input types (required, multi) | Text / image / audio / video; on image models text = text-to-image and image = image-to-image (checking image shows the reference-image upload in the user-side draw editor) |
| Output formats (required, multi) | Text / JSON |
| Is reasoner / thinking closable / supports web search | Drives the [user-side toggles](../model/model.md#capability-differences) |
| Properties | JSON editor, e.g. TTS voices `{"voices":[...]}`; image models can set `sizes`, `max_images` (per-run count), `qualities` (empty = unsupported), `is_support_seed`, `max_ref_images` (reference-image limit, 1 by default) — the user-side draw form renders its fields from these declarations |
| Context window, max input/output tokens | Numbers |

Row actions: **edit, enable/disable, set free / set paid, delete**.

Integrating a brand-new platform (database config + optional code): [Model Platform Integration Guide](../../dev/model-platform-integration.md).

## Characters & Presets

- **Characters**: page banner reads "In this system a character is an AI persona"; browse all users' characters (title, persona, total tokens, context flag); edit/delete;
- **Preset characters**: maintain the user-side preset library: title, **type** (11 categories), description, persona, **knowledge base name** (placeholder: "Leave empty to skip auto-creating a knowledge base" — when set, copying the preset auto-creates a same-named dedicated base).

## Knowledge Base Management

Search: title, owner name, public flag, time.

Table: name, owner, document count, vector count, like count, public flag, plus the full configuration folded in a column: split overlap, split strategy, max tokens per segment, ingest model, max retrieval count, min retrieval score, LLM temperature, system prompt.

The edit dialog mirrors the user-side create form (custom-separator presets `\n\n (paragraph)`, `\n (newline)`; free input); edit only, no create.

## MCP Management

Register / maintain MCP services. Edit form:

| Field | In-app hints (translated) |
|---|---|
| Transport | SSE (tagged "deprecated" + alert: "SSE is deprecated by the new MCP spec; use Streamable HTTP for new services") / streamable-http / stdio |
| Install type | docker / local / remote / WebAssembly |
| SSE URL, SSE timeout (s, default 30) / STDIO command & args | Shown per transport |
| Parameters | Columns: **parameter name** ("must match the parameter name in the MCP Server"), **parameter title** ("display only, to convey meaning"), value, **sensitive** ("sensitive information is stored encrypted"); "+add parameter" |
| Parameter definitions | "Definitions users fill with actual values later" — drives the user-side configure dialog |
| Website, description, enabled | — |

## Workflow Orchestration

- **Components**: maintain canvas node components. Name hints: "1. The name is the component's unique identifier and cannot change after saving" / "2. Letters only (a-z, A-Z), no spaces"; display order: "components' order in the designer, ascending"; Start/End cannot be disabled or deleted;
  - The **config** of `HttpRequest` (`component_config`, a JSON object) controls what the HTTP request node may access. Access-control keys start with `acl_`; any other key is stored untouched. The defaults, which the editor shows filled in:

    ```json
    {"acl_request_scope":"public","acl_allow_protocols":["http","https"],"acl_allow_hosts":[],"acl_allow_ports":[],"acl_deny_hosts":[],"acl_deny_ports":[]}
    ```

    Each request is checked in order and the first match decides:

    1. protocol not in `acl_allow_protocols` → denied;
    2. port in `acl_deny_ports`, or host in `acl_deny_hosts` → denied;
    3. host in `acl_allow_hosts` and `acl_allow_ports` is empty or lists the port → allowed;
    4. `acl_request_scope` decides: `public` (default) allows public addresses only, `private` allows non-public addresses only, `all` allows everything, `none` allows nothing.

    `acl_allow_hosts` and `acl_deny_hosts` accept 4 forms:

    - `example.com`: matches this domain only;
    - `.example.com`: matches this domain and all its subdomains;
    - `10.0.0.1`: a single IP address;
    - `10.0.0.0/8`: a CIDR block covering `10.0.0.0` to `10.255.255.255`.

    The first two forms match the host name in the URL, the last two match the resolved addresses.

    Note:

    - a name-based entry does not catch a request that uses the IP address instead;
    - for a block entry, every address the host name resolves to must fall inside it before the target is allowed, while the deny lists reject as soon as any single address matches.

    `acl_allow_ports` needs a non-empty `acl_allow_hosts`. For example, `"acl_request_scope":"private"` keeps the node inside the intranet, and `"acl_allow_hosts":["api.example.com"],"acl_allow_ports":[443]` opens one public API on top of the default rules.

    The check also runs on the resolved addresses and again on every redirect hop, so DNS rebinding and redirects cannot bypass it. A refused request fails the workflow run and names the node, the refused address and the reason. When a user saves a workflow, HTTP request nodes that a name-based rule (protocol, port or deny list) will refuse are pointed out in a message, without blocking the save. Users see the effective rules in the read-only **Access Rules** section of the node.
  - The **config** of `MailSend` carries the same `acl_` keys; the decision order, the host-entry forms and the notes above apply to the SMTP server of a custom sender as well. The only difference is the protocol set: `acl_allow_protocols` allows `smtps` only, and the defaults fill it in as `["smtps"]`. When a user saves a workflow, mail send nodes that a name-based rule (protocol, port or deny list) or an IP-address target will refuse are pointed out in a message, without blocking the save. A target refused at send time fails the run and the message names the node and the reason. Users see the effective rules in the read-only **Access Rules** section of the node.
- **Flows**: all workflows' title, public flag, enabled flag, creator; edit / toggle / delete.

## Token Monitoring

Read-only. Filters: username, platform, model name, **source type**, request time range.

Table: username, source type, platform, model, **input tokens, output tokens, duration (ms)**, request time.

Source types: unknown, character chat, KB Q&A, KB indexing, workflow node, agent, long-term memory extraction, long-term memory analysis — useful to locate where quota goes (indexing and memory extraction consume tokens too).

## System Settings

| Page | Description |
|---|---|
| **Storage** | Shows the current location (local / Aliyun OSS). Local: "files stored on the server's disk"; OSS: fill in access key id / secret / bucket / endpoint, then save and enable |
| **ASR** | Pick an ASR model (platform follows), max recognition duration (s), max file size (KB) |
| **TTS** | Banner (translated): "Synthesizer side — 1. Client: use the client's (e.g. browser) TTS, ignoring model/platform parameters, free. 2. Server: server-side synthesis via LLMs such as cosyvoice-v2, usually paid."; pick the side + TTS model |
| **Quota configuration** | Note: "**changes take effect within 10 minutes**". Four dimensions: tokens (daily/monthly max), requests (daily/monthly count), images (daily/monthly count), chat (daily/monthly questions) |
| **Rate limits** | Note: "changes take effect within 10 minutes". Text requests and image generation each set "requests + time window (minutes)" |
| **Credential Re-encryption** | After an AES key change, decrypts credentials stored with the previous key and re-encrypts them with the active one — see "Credential Re-encryption" below |

## Credential Re-encryption

Server-side credentials are encrypted with an AES key (`ADI_ENCRYPT_AES_KEY` in the deployment config). After the key is changed and the server restarts, credentials encrypted with the old key fail to decrypt: three failed decryptions across any surface trigger a full probe; every admin page shows a red banner at the top listing the affected items (model platform keys, system configurations, workflow mail node passwords, MCP preset parameters, user MCP parameters, external API keys), the platform list marks affected keys as "Decrypt Failed", the OSS section of the storage settings page flags the failure, and the user side shows a notice ("The system encryption configuration may have changed and some features are temporarily unavailable. Please contact your administrator."). Until the banner clears, do not save an affected row after editing other fields: for platform keys, system configurations and workflow mail node passwords, saving an undecryptable credential as blank is rejected with an error that asks you to refill it or run the re-encryption; external API keys and MCP parameters have no such guard — their decryption failure surfaces as errors when the feature runs.

Re-encryption takes three steps (mirrored by the step bar on the feature page):

1. **Start the service with the new key**: change `ADI_ENCRYPT_AES_KEY` in the deployment config and restart — boot always succeeds, items not yet re-encrypted fail to decrypt, and every admin page shows a red banner;
2. **Preview scope**: open System Settings → Credential Re-encryption, enter the previous key, click "Preview scope", confirm in the dialog and wait for it to finish — the system rewrites, item by item, every credential the old key can open; repeating the sweep is safe; the banner disappears when it finishes;
3. **Restart the service**: restart the server once so in-memory model services and config caches refresh.

Note: the previous key must be exact — a wrong key may rewrite individual values incorrectly. Re-encryption does not protect backups taken before it. In one scenario (the remote embedding platform's key failing to decrypt) the server cannot start; restore the previous key to boot, run the re-encryption, then switch to the new key.

## File Cleanup

The files listed under **File Cleanup** are **not all files, but files the system has judged unreferenced after a reference check** — uploaded beyond the protection period and currently referenced by no chat message, draw record, knowledge-base document or workflow. Files in use never appear here, and the system verifies once more before actually deleting.

Filters: file name, owner name.

Table: file name, type, size, owner, create time, preview (images are directly viewable — spot checks rely mainly on the preview).

**Manual cleanup**: single-row delete and multi-select delete within the current page; before each delete the system re-verifies references — a file with a newly found reference is rejected with the reason reported, and the remaining files in a batch continue one by one.

**Automatic cleanup switch**: File Cleanup → Cleanup Settings (`file_gc_enabled`), off by default. When enabled, a scheduled job reclaims files in two stages: it first marks them (a recoverable state) and physically deletes them from storage only after one month. The switch takes effect **immediately** — the next job round runs with the new value (the job reads the switch straight from the database each round, unlike quota/rate-limit configs that are "effective within 10 minutes" via cache).

**Automatic vs manual deletion at a glance**:

- Shared: the candidate judgment is the same source (appearing in the list means the reference check passed); files inside the protection period never enter any deletion path; every delete re-verifies references at execution time and only proceeds when none remain.
- Different: trigger (scheduled job automatically vs an admin operating the menu), who confirms (system judgment vs human spot check), timing (mark first, physically delete after one month vs physical deletion immediately once verified), reversibility (recoverable while marked vs final once deleted), switch (automatic cleanup requires the switch on; the manual menu is always available).

## System Log

Shows the append-only rows of the system log table `adi_sys_log`, newest first, filterable by scene, operator and time range. Columns: id, time, scene, operator, duration (ms), remark, before, after.

Scenes include: **service startup** (one row per instance per boot, remark records the instance IP and the duration column the startup time, to tell multiple instances apart), **credential re-encryption** (remark carries the per-surface counts, duration the sweep time), and **system config** (`sys_config:<name>`, with before/after holding the stored values — ciphertext for encrypted rows). System-initiated rows show "System" as the operator; unspecified operators show "Unspecified".

---

Previous: [Prompt Store](../prompt-store.md) · Next: [API Reference](../../api/index.md)
