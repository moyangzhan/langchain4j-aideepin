# Apps & Workflows

> [← User Guide](../index.md) · [简体中文](../../../cn/guide/workflow/workflow.md)

The **Apps** entry in the sidebar is where workflows live: visually orchestrate processing nodes into automated AI flows (translation, FAQ compilation, multi-step content generation), build once and run repeatedly, or trigger them via API.

## My Apps

- The sidebar has **Mine / Public** tabs;
- Click an app to open its run page; hovering over an item reveals the edit controls.

### Creating an App

1. Click **New App**;
2. Fill in the form:

| Field | Description |
|---|---|
| Node | Display name |
| Title (required) | App name, e.g. "Translator" |
| Remark | Purpose |
| Public | Others can see and copy it once public; when copied, anything in the nodes the copier has no access to (passwords, API keys, knowledge bases) is left out — see Inaccessible Data on Copy below |

3. After confirming, you land on the app page.

### Editing / Deleting an App

Buttons in the edit dialog:

| Button | Description |
|---|---|
| Update | Save changes to the current app |
| Save as new | Saves the app as a new one |
| Delete | Confirms "Inputs and outputs will be deleted together. Continue?" — run history is deleted as well |

> [!NOTE]
> Non-creators opening a public app get view-only mode — the save button is disabled with the hint "Only the workflow's creator can save". To modify someone else's app, use **Copy** in the more menu to get your own editable copy. The copy leaves out any values the copier has no access to; fill them in again before running it.

## Inaccessible Data on Copy

When a workflow is copied, values in its nodes that the copier has no access to are left out: credentials such as passwords and API keys are always cleared, and a referenced knowledge base is cleared when the copier cannot read it.

The nodes currently affected:

| Node | Field |
|---|---|
| HTTP Request | header values: the common non-sensitive ones (accept, accept-encoding, accept-language, cache-control, connection, content-type, referer, user-agent) are kept; any other header keeps only its name and its value is cleared |
| Mail Send | the sender's email password |
| Knowledge Retrieval | the referenced knowledge base (cleared when the copier cannot read it) |

Nodes whose values were left out of a copy are marked yellow, prompting you to fill them in again. At run time, a node still referencing a knowledge base the user running it cannot read fails with "Data not found".

## Layout

Top bar: app title, the **Workflow ↔ Requests** view switch (hover: "Switch to flow / request list"), and the more menu (**Edit / View**, **Copy**, **API**).

- **Workflow view**: the canvas editor;
- **Requests view**: the run history of this app.

<figure>
  <img src="../../../image/cn/guide/workflow/workflow-01.png" alt="App page">
  <figcaption>App page</figcaption>
</figure>

## Editing a Workflow

1. Click **Edit** in the top-bar more menu to enter edit mode;
2. Drag nodes from the left **node panel** onto the canvas (grouped by component);
3. Connect nodes into a flow;
4. Select a node and configure it in the right **properties panel** (name + component description + parameters);
5. **Run** tries the flow on the canvas; **Save** persists your changes; **Re-layout** re-arranges node positions;
6. Delete a node with its own delete control.

> [!WARNING]
> **Only one start node** is allowed — dragging a second one triggers a warning. The start node is the flow's only entry.

### Variable References (prompt boxes, general rule)

Input boxes with the variable icon (prompts, query content, mail subjects…) support variables; the grey hint above the box reads:

1. Use curly braces to reference variables defined in **Inputs**, e.g. `{var_name1}`;
2. Use `{input}` to reference the default execution result of the previous node.

## Available Nodes (17)

### Basic nodes

#### Start

Defines input variables (**+Add variable**): name, label, type (text / number / file / boolean), required, multiple, max files (file type only); plus an opening message.

#### End

Assembles the output (variables allowed); default text "Task completed".

#### Generate answer

Calls an LLM to generate the reply. Prompt tooltip (translated): "If empty, the output of the previous node is used as the prompt".

#### Human interaction

Pauses for user input; "pre-input hint" is shown while paused.

### AI nodes

#### Agent

Autonomous node: pick a character; prompt (empty = previous node's output); capability switches **RAG / MCP tools / web search** ("The model does not support web search" beside the switch when unsupported).

#### Image generation

Model picker (image models from all platforms), prompt (empty = previous output), size (follows the selected model's configuration), quality and seed (shown per the selected model's capabilities, + "Random generate"); text-to-image only, no reference images.

> This node covers what the early "OpenAI image" node offered and is recommended for new workflows; the "OpenAI image" node remains available on upgraded deployments (not provisioned on fresh deployments) and saved workflows are unaffected.

#### Document extraction

Extracts text from uploaded files. If the start node has no file-type input: "The start node has no file-typed parameter; add one first".

#### Keyword extraction

Model + keyword count.

#### FAQ extraction

Model + question count, country/region, language.

#### Classification

Model + categories (one name per category), each routed to its next node.

### Knowledge nodes

#### Knowledge retrieval

Searches the selected knowledge base:

| Parameter | Description |
|---|---|
| Knowledge base | The base to search |
| Query content | Variables allowed |
| Top-k | Slider |
| Min score | Slider |
| Strict mode | Tooltip (translated): "Strict: strictly match the knowledge base; no result → 'no answer'. Lenient: no result → pass the question to the LLM." |
| Default reply | Tooltip: "Used when there is no answer" |

### Logic nodes

#### Condition

- Each condition group is **AND / OR**:
  - AND: "Jumps to the node below when **all** conditions above are met";
  - OR: "Jumps to the node below when **any** condition above is met";
- **Fallback**: "When none of the {count} branch cases above match, this case applies automatically and jumps to the node specified below";
- At least one condition and one branch case must remain (validated on delete).

#### Template

Composes text from a template with `{var}`, `{input}`.

### Integration nodes

#### HTTP request

- **Configuration**: Timeout (s), retries, headers (+add), params (+add), Content-Type.
- **Strip HTML**: tooltip (translated): "Turn it on if the response is HTML and only the main content is needed."
- **Output variables**: `status_code` (HTTP status code), `output` (response body).

**Access rules**:

- By default the node may only request public addresses over `http`/`https`; loopback, intranet, link-local and other non-public addresses are refused, and so is every redirect hop that leads to one.
- Administrators can relax or tighten these rules for their deployment in the admin console: open the `HttpRequest` component under **Workflow Orchestration → Components** and edit its **Properties**.

A refused request fails the workflow run, and the failing node is marked with the error message:

> Node "Call the intranet API": The HTTP request node is not allowed to access http://10.0.0.5: it resolves to the non-public address 10.0.0.5, and only public addresses are allowed.

- **At save time**: the protocol, the port and the deny list need no name resolution, so they are checked when you save. If a node's address is refused by these rules, a message points the node out so you can fix it and save again. The message does not block the save.
- **At run time**: the address a domain resolves to and the target of each redirect are only known, and checked, at run time; the user is notified only when one of them is refused.

#### Email

Sender (system / custom); custom: SMTP server (e.g. smtp.exmail.qq.com), port, sender name / email / password; recipients (required, comma-separated), cc, subject (required), body (required, variables allowed).

#### Google search

Query (tooltip: empty = previous node's output), result count, country/region, language.

<figure>
  <img src="../../../image/cn/guide/workflow/workflow-02.png" alt="Properties panel">
  <figcaption>Properties panel</figcaption>
</figure>

## Running & Requests

1. **Run** on the canvas (or launch from the app page): fill in the start node's inputs (files: TXT, PDF, DOC, DOCX, XLS, XLSX, PPT, PPTX, ≤ 10MB);
2. A **request** record is created; the **requests list** shows the run history (paged);
3. Click a record to view its **execution detail**: each node's inputs/outputs, file previews (files without inline preview can be downloaded);
4. Flows with a **human interaction** node pause with "Paused, waiting for user input…" plus the configured hint; type **text** in the input box to resume (file inputs are accepted only in the start node's input area);
5. Records can be deleted or cleared ("Inputs and outputs will be deleted together. Continue?");
6. When a node fails, the run ends and the error at the top names the node and the reason; the node's card gets a red border in the execution detail, and during a live run the card shows the reason too and is scrolled into view. When you run from the canvas, the failed node is also marked red and brought into view and selected, which opens its settings panel; hover the red icon in its title bar for the reason. A run started from the **requests list** leaves the same mark, which you see the next time you open the canvas. The mark clears when you save or run again.

> [!TIP]
> When debugging a new workflow, run it end to end with a minimal input first — a short text or one small file — then inspect each node's inputs/outputs in the detail view to locate the problematic node.

## API

The **API** item in the more menu generates this app's API key and docs; trigger it from external systems via `POST /ext/v1/workflow/run` — see [API Reference · Workflow](../../api/workflow.md).

---

Previous: [Knowledge Base Q&A](../knowledge-base/kb-qa.md) · Next: [Services & Tools](../mcp/mcp.md)
