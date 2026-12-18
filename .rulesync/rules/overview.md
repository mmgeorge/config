---
root: true
globs:
  - '**/*'
---
# Repository Purpose

This repository holds the user's dotfiles: Neovim, Nushell, WezTerm, Git, and the Rulesync sources for every assistant CLI. A change here alters tool behavior across unrelated projects, so treat it as operational infrastructure rather than a single application.

# Test fixture privacy

Always turn examples supplied by a user or provider into synthetic fixtures before writing tests. Reproduce the behavior in an unrelated domain. Rename every application variable, function, type, field, module, and path, and replace identifying literals, comments, and data. Keep only the syntax or relationships the test needs. Apply the same rule to test names, expected output, snapshots, and recordings. Do not copy proprietary logic, credentials, or raw transcripts.

# Persisted Data Compatibility

- **Table changes:** Before implementing a table change, get explicit user approval. Give the current and proposed application table counts for each affected database. Name every added, removed, renamed, or structurally changed table and explain what happens to existing data. For every new table, explain what it stores and why an existing table cannot serve that purpose. This approval is required even for an in-place migration.
- **Compatibility version bumps:** Get explicit user approval before bumping a persisted-state compatibility version. Explain the incompatible change and identify the existing work the new version would hide.
- **Preferences and display state:** Ignore an obsolete preference or display marker without resetting surrounding data, bumping the store version, or adding a legacy reader. Preserve unrelated settings and user-authored configuration. When a supported setting changes format, try to migrate it and report failures instead of silently resetting it.

The **Persisted history** section in `.rulesync/rules/forge-history.md` defines when Forge migrates in place and when it uses a fresh state directory.

# Cross-Platform Scripting

Every supported environment, Windows and macOS, provides Nushell, so shared workflows belong in one Nushell implementation.

- Write new repository scripts, launchers, and orchestration in Nushell.
- Use PowerShell, `cmd`, or batch files only as narrow adapters for platform-native operations such as Windows APIs, the registry, or toolchain initialization. Do not duplicate a workflow per platform.

# Rulesync Sources

Rulesync generates every provider file, such as `AGENTS.md`, `CLAUDE.md`, `GEMINI.md`, `.agents/`, `.claude/`, `.codex/`, `.copilot/`, and `.gemini/`. Edit the Rulesync source, never the generated file, because the next generation overwrites it.

- **Local scope:** `.rulesync/` holds rules and skills that apply only to this repository. Do not add MCP servers, commands, hooks, permissions, or subagents there unless `rulesync.jsonc` enables them. Dry-run with `rulesync generate --dry-run`.
- **Global scope:** `rulesync-global/.rulesync/` holds rules, skills, subagents, MCP servers, hooks, and commands that load in every repository for Claude Code, Codex CLI, Copilot CLI, and Antigravity CLI. Dry-run with `rulesync generate --dry-run --config rulesync-global/rulesync.jsonc --input-roots rulesync-global/.rulesync --global`.
- **Codex permissions:** Keep the `permissions` feature off the global `codexcli` target. Harness owns Codex approvals, and a generated Codex exec policy can reject an operation before Harness receives its approval request.
