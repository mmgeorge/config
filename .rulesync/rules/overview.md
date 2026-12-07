---
root: true
globs:
  - '**/*'
---
# Repository Purpose

This repository holds the user's dotfiles: Neovim, Nushell, WezTerm, Git, and the Rulesync sources for every assistant CLI. A change here alters tool behavior across unrelated projects, so treat it as operational infrastructure rather than a single application.

# Persisted Data Compatibility

Before implementing a database table change, show the user the current and proposed application table counts for each affected database. Name every table being added, removed, renamed, or structurally changed and explain what happens to existing data. For each new table, explain what it stores and why an existing table cannot serve that purpose. Get explicit user approval for the proposed table changes, even when the persisted-state version stays the same.

Get explicit user approval before bumping a persisted-state compatibility version. Explain what changed and which existing work the new version would hide. In pre-alpha, prefer proposing a fresh store when a change fundamentally reorganizes session storage or recovery. Each build supports only its current session format. A bump hides older sessions and plans from listing, preview, inspection, fork, and resume. Remove the superseded runtime readers, writers, and fallback branches as part of the cutover. Never add migrations or compatibility paths for outdated sessions.

- If a preference is no longer honored or a piece of display state is obsolete, ignore just that value. For example, changing how a review tracks viewed lines can reset its viewed markers, not its comments, plan, or session. Do not bump the store version or add a legacy reader for that value. Preserve unrelated settings and user-authored configuration. When a supported setting changes format, try to migrate it and report failures rather than silently resetting it.
- Review changes to required database schema, serialized records, and recovery semantics before writing into an existing store. If old and new processes cannot safely use it, pause and request approval for a bump rather than reusing the version. A performance-only index change does not require a bump.
- For an approved bump, finalize the schema and version together and use a fresh version directory. Already-running executables keep their own version leases. Cleanup must skip and report live owners and leave persistent settings untouched. If an intermediate build has already written an incompatible format under the approved version, ask before choosing another version.
- Validate the version and required schema at the first database-open boundary, before starting owners, recovery, or prompt admission. A matching version number is insufficient: reject missing required tables or other incompatible structure explicitly, without silently resetting or migrating disposable state. Apply the same validation to read-only opens.
- Preserve the actual cause of database-open and startup failures in logs and the UI. An unavailable session must explain the failure and reject execution requests instead of silently accepting prompts that cannot run.
- Cover fresh initialization, rejected old/new versions, and a matching-version database with missing required schema. For a bump, verify that fresh state works alongside a live old version, stale state can be removed, and persistent settings survive.

# Cross-Platform Scripting

Every supported environment, Windows and macOS, provides Nushell, so shared workflows belong in one Nushell implementation.

- Write new repository scripts, launchers, and orchestration in Nushell.
- Use PowerShell, `cmd`, or batch files only as narrow adapters for platform-native operations such as Windows APIs, the registry, or toolchain initialization. Do not duplicate a workflow per platform.

# Rulesync Sources

Rulesync generates every provider file, such as `AGENTS.md`, `CLAUDE.md`, `GEMINI.md`, `.agents/`, `.claude/`, `.codex/`, `.copilot/`, and `.gemini/`. Edit the Rulesync source, never the generated file, because the next generation overwrites it.

- **Local scope:** `.rulesync/` holds rules and skills that apply only to this repository. Do not add MCP servers, commands, hooks, permissions, or subagents there unless `rulesync.jsonc` enables them. Dry-run with `rulesync generate --dry-run`.
- **Global scope:** `rulesync-global/.rulesync/` holds rules, skills, subagents, MCP servers, hooks, and commands that load in every repository for Claude Code, Codex CLI, Copilot CLI, and Antigravity CLI. Dry-run with `rulesync generate --dry-run --config rulesync-global/rulesync.jsonc --input-roots rulesync-global/.rulesync --global`.
- **Codex permissions:** Keep the `permissions` feature off the global `codexcli` target. Harness owns Codex approvals, and a generated Codex exec policy can reject an operation before Harness receives its approval request.
