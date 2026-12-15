# Agent Guide

This file is for AI coding agents working in this repository. [CONTRIBUTING.md](CONTRIBUTING.md) is the source of truth for contribution rules; where this file and CONTRIBUTING.md disagree, CONTRIBUTING.md wins.

## Before Writing Code

1. Confirm the project root.
2. Read [README.md](README.md) — the project's entry point and documentation index.
3. Read [CONTRIBUTING.md](CONTRIBUTING.md) before writing code — branch naming, commit convention, code style and comment rules, database migrations.
4. Read the docs relevant to the task under `docs/en/` and the README of each module you touch.

## Project Structure

| Path | What it is |
|:-----|:-----------|
| `server/` | Backend — Spring Boot with langchain4j and langgraph4j, built with Maven on JDK 21 |
| `server/adi-common/` | Almost all business code: services, entities, mappers, the workflow engine and its nodes, RAG, memory |
| `server/adi-chat/` | Controllers of the user-facing API, including the external API (`controller/externalapi`) |
| `server/adi-admin/` | Controllers of the admin API |
| `server/adi-bootstrap/` | The launch module (`BootstrapApplication`) |
| `server/db_migration/` | Numbered SQL migration scripts plus the full baselines; upgrades are run by hand |
| `admin-web/` | Admin dashboard — Vue 3, Naive UI, Vite |
| `user-web/` | User-facing web app — Vue 3, Naive UI, Vite |
| `docs/` | VitePress documentation, `en/` and `cn/` |
| `docker/` | Docker Compose file and nginx configuration for deployment |

`server/`, `admin-web/`, `user-web/` and `docker/` each have a README with setup and build steps.

## Comment Rules

The full rules live in CONTRIBUTING.md under *Backend (Java)*. The points agents get wrong most often:

- Write code comments in English only.
- Keep comment lines within 100 characters where possible; when a sentence runs past that, break at a sentence or clause boundary (after a period, comma, semicolon or colon) rather than mid-phrase, even if the line ends up a little longer. Do not split a sentence that fits within 100 characters.
- Add no Javadoc when the name, the signature and a short body already say everything.
- No inline comments inside method bodies. No step-by-step narration and no design rationale.
- When the user gives Chinese text for a comment, turn it into idiomatic English, written for English readers rather than translated word for word.
- When you add or change a comment, list each one in your reply next to its Chinese meaning, so that the content can be reviewed:

  | Comment in the code | 中文意思 |
  | --- | --- |
  | Returns the workflow with the uuid when the user may use it, otherwise null. | 按 uuid 取用户可用的工作流，不可用时返回 null |

- Keep the comments owned by the code you change in step with it, and delete the ones that are no longer true.

## How to Work

### 1. Understand Before You Code

Do not edit code right away. Before implementing:

- Be clear about the goal.
- Read the surrounding code and look for the existing way the project already solves this — reuse existing services, helpers and mappers.
- Check the impact of the change.

If several approaches are reasonable, the requirements are unclear, or the change has architectural impact, first state your understanding, assumptions and trade-offs. Do not hide uncertainty.

### 2. Prefer the Simple Solution

Choose the simplest implementation that is clear and maintainable.

Do not:

- implement features that were not asked for;
- design for hypothetical future needs;
- create complex abstractions for one-off code;
- add configuration that has no real use.

If an implementation turns out clearly more complex than the task needs, simplify it first.

### 3. Keep Changes Small

When changing existing code, change only what the task needs.

Do not:

- refactor unrelated code along the way;
- restyle nearby code that the change does not touch;
- delete old code the change does not affect;
- change structure that does not need to change.

Keep the existing style, architecture and module boundaries.

If you notice a potential bug, dead code or something else worth improving outside the task, report it in your reply instead of changing it.

### 4. Scope Check

Every change should answer: why does the current task need this? If you cannot tie it to the request, do not make the change.

### 5. Work Toward a Verifiable Goal

Do not stop at "it works". Define how the result will be verified.

Bug fix:

1. Reproduce the bug, or write a failing test.
2. Change the code.
3. Add or update the test.
4. Verify it passes.

New feature:

1. Define the expected behaviour.
2. Implement it.
3. Add tests.
4. Verify.

Larger tasks: give a short plan first, each step with its verification.

### 6. Verify Before Reporting

Run the checks in proportion to the risk:

- Non-logic changes (copy, strings, styles): compile or type-check only; no test run needed.
- Local logic changes: the affected module's tests plus a compile check; no full test run needed.
- Large or cross-module changes: the full check.

The same commands CI runs (`.github/workflows/ci.yml`):

| Area | Command |
|:-----|:--------|
| server | `cd server && mvn -B -ntp test` (JDK 21) |
| user-web | `cd user-web && pnpm run type-check && pnpm lint` |
| admin-web | `cd admin-web && pnpm lint && pnpm run type-check` |
| docs | `pnpm run docs:build` |

Report what you changed, how you verified it, and the result.

### 7. Project Docs First

Do not guess the design from code alone. Start from README.md and the docs it links:

- `docs/en/dev/` — architecture, database, capability docs
- `docs/en/api/` — API reference
- `CONTRIBUTING.md` — code and migration rules

### 8. Git Safety

Unless the user explicitly asks, do not run:

- `git commit`
- `git push`
- `git reset`
- `git checkout --`

Only make and verify the code changes. Commit and push are separate permissions: a request to "commit" allows only `git commit`, not a push. Do not push because "the commit was approved" or "to keep the remote in sync", and do not push by default when finishing a task.

### 9. Dependencies

Before adding a dependency, explain:

- why it is needed;
- whether an existing dependency already covers it;
- its impact on the project.

Do not add a large dependency without permission.

### 10. Writing in Replies

When explaining technical issues:

- use common technical vocabulary (field, call chain, entry point, and so on);
- distinguish facts, inferences and suggestions; a conclusion must point to a file or line;
- when an internal term such as an error code (`A_WF_NOT_FOUND`) first appears, give its plain meaning.

Do not use:

- literary or metaphorical phrasing;
- vague adjectives such as "elegant" or "impressive";
- coined slogans in place of a technical description.
