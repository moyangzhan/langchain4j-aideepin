# Contributing Guidelines

> **[🇨🇳 中文版](CONTRIBUTING.zh-CN.md)** | English

Thank you for your interest in LangChain4j-AIDeepIn! We welcome all forms of contribution.

## How to Contribute

- **Bug Reports** — Open an Issue describing the problem and steps to reproduce
- **Feature Suggestions** — Open an Issue describing the use case and expected behavior
- **Documentation Improvements** — Submit a PR directly to fix errors or add details
- **Code Contributions** — Follow the process below to submit a PR

## Code Contributions

> **TL;DR** — You're good to submit a PR if you:
> - Pass the project's built-in lint checks (frontend) or Sonar / similar tool checks (backend)
> - Verify successful compilation and local execution
> - Keep your code style consistent with the existing codebase

### Branch Naming

- `feature/xxx` — New features
- `fix/xxx` — Bug fixes
- `docs/xxx` — Documentation updates
- `refactor/xxx` — Code refactoring

Create branches from `main`.

### Commit Convention

Follow the [Conventional Commits](https://www.conventionalcommits.org/) format:

```
<type>(<scope>): <subject>
```

**Types:**

| Type | Description |
|:-----|:------------|
| feat | New feature |
| fix | Bug fix |
| docs | Documentation update |
| style | Code formatting (no logic changes) |
| refactor | Refactoring (not a new feature or fix) |
| perf | Performance improvement |
| test | Test related |
| build | Build or dependency changes |
| ci | CI configuration changes |
| chore | Miscellaneous |
| revert | Revert a commit |
| wip | Work in progress |
| workflow | Workflow related |
| types | Type definition changes |
| release | Release version |

**Scope (optional):** `server`, `admin-web`, `user-web`, `docker`

**Subject:** Concise description of the change, max 108 characters.

**Examples:**

```
feat(server): add DeepSeek model adapter
fix(admin-web): fix knowledge base list pagination issue
docs: update deployment guide
```

### Code Style

Overall, keep your code style consistent with the existing codebase.

#### Backend (Java)

- Use your IDE's default formatting
- JDK 21 language features
- **Comment conventions**:
  - **What to write**: comments state *why*, not *what*. The code already says what it does. Keep only what cannot be inferred from the code — non-obvious constraints, invariants that are easy to break, and externally observable contracts. Do not write design rationale or step-by-step walkthroughs.
  - **Not every member needs a comment.** Skip the Javadoc when the name, the signature and a short body already say everything — simple records, DTO fields and one-line helpers need none.
  - **No inline comments inside method bodies.** If a method needs explaining, put it in the method's Javadoc instead.
  - **Javadoc states only the necessary information**, such as the behavior, thresholds, applicable scope and caveats of a class or method. Do not narrate steps (Redis key layout, hashing steps, ordering), and do not explain design decisions (why it is split this way, why the logic lives here, why this order).
  - **Language**: code comments are written in English only.
  - **Line breaks**: lines stay within 100 characters where they can; when a sentence runs past 100 characters, break at a natural boundary — after a period, comma, semicolon or colon — rather than mid-phrase, even if the line ends up a little longer. Do not split a sentence that fits within 100 characters.
  - **Multi-step or multi-condition logic**: use a numbered list (`1. 2. 3.`), one point per line, max 100 characters each; do not use HTML `<ul>`/`<li>`.
- **Comment convention for compatibility/transitional code**: transitional components (legacy-data migration runners, one-off backfills, e.g. `SegmentNeo4jBackfillRunner`) must document five points in their class-level Javadoc, all mandatory:
  1. **Role**: mark it as compatibility code; reference the formal migration it mirrors (e.g. SQL migration number) and its activation condition (e.g. config flag);
  2. **Purpose**: which refactor introduced it and what problem it solves;
  3. **Behavior**: what it does, its inputs and outputs;
  4. **Safety constraints**: ordering guarantees for irreversible operations (e.g. "confirm rows persisted before clearing source data"), idempotency and crash-recovery semantics;
  5. **Removal criteria**: verifiable conditions (log signatures / queries) under which the class can be deleted entirely.

#### Admin Web (admin-web)

- Prettier + ESLint: 2-space indent, no semicolons, single quotes
- Check: `pnpm lint`
- Auto-fix: `pnpm lint:fix`

#### User Web (user-web)

- @antfu ESLint: tab indentation
- Check: `pnpm lint`
- Auto-fix: `pnpm lint:fix`

### Database Migrations

Schema changes ship as numbered SQL scripts (`server/db_migration/NNN_*.sql`, incrementing); the project uses no automatic migration tooling — upgrades are run manually by deployers (see the [deployment docs](docs/en/deployment/upgrade.md)).

- New schema or data changes: add a new script with the next number;
- **Migration files shipped in a release are frozen**: once released, a script is never modified — follow-up changes (including fixes to released scripts) go into a new numbered script; unreleased scripts may still be edited directly;
- Keep the full baselines (`all_ddl.sql`, `all_dml*.sql`) in sync with the incremental scripts (they serve fresh installs);
- For in-script comment conventions (bilingual header layout, `Section N` / `Step N-M` numbering, one sentence per line), see `018_document_ingest_override.sql`.

### PR Process

1. Fork this repository
2. Create a feature branch from `main` (e.g. `feature/add-xxx`)
3. Commit your code following the commit convention above
4. Make sure the following checks pass before submitting your PR:
   - **Backend** (requires JDK 21): `mvn test` passes under `server/`
   - **Frontend**: `pnpm lint` passes; `user-web` also passes `pnpm run build` (type check + build), `admin-web` also passes `pnpm run type-check`

   These checks run automatically on every pull request — a failing check blocks the merge.
5. Push to your fork
6. Open a Pull Request against the `main` branch

**PR description should include:**

- Summary of changes
- Related Issue number (e.g. `Closes #123`)
- Testing instructions (how to verify the changes)

## Issue Guidelines

### Bug Reports

Please include:

- **Environment**: OS, JDK version, browser, project version
- **Steps to Reproduce**: Step-by-step description of how to trigger the issue
- **Expected Behavior**: What you expected to happen
- **Actual Behavior**: What actually happened (screenshots or logs are helpful)

### Feature Requests

Please include:

- **Background**: The problem or use case you're facing
- **Expected Behavior**: How you'd like it to be resolved
- **Alternatives**: Other approaches you've considered (optional)
