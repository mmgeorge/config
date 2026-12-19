# Harness migration debt

## Native child summaries

Earlier native child notices lack the compact summary in `notice.detail_json`.
The saved timeline uses the recorded identity and lifecycle state for these
rows and leaves missing measurements blank. At the next approved fresh
history format, require the summary for native child notices and remove
the metadata fallback. Preserve child links across inherited exchanges.

## Require an exchange workspace

`session.workspace_path` is the last workspace that owned the conversation.
It cannot tell us where an earlier exchange ran once the conversation moves.
New exchanges record their own `workspace_path` and `repository_id`.
`session.repository_id` identifies the last repository for the session picker.

The in-place upgrade keeps `exchange.workspace_path` nullable because older
exchanges have no recorded workspace. Treat a missing path as unknown. Do not
backfill it from the session's current workspace.

At the next approved fresh history format, make `exchange.workspace_path`
`NOT NULL` and remove the unknown-path case from readers and fixtures. Keep
both repository IDs nullable because a workspace need not belong to Git.
