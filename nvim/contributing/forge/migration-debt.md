# Harness migration debt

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
