# Provider retry policy

An adapter can authorize a retry only through a failed native turn result. [Harness](architecture/harness.md) then checks what happened during that attempt. An acknowledgement, a disconnected transport or a diagnostic that sounds temporary cannot authorize a retry on its own.

## Lifecycle

[TurnReport::can_replay](../rust/crates/forge-harness/src/session/provider/turn_report.rs) checks what the provider and Forge tools already did. Starting a child agent, running a tool, changing files or submitting a plan can each block a retry. The [provider thread](../rust/crates/forge-harness/src/session/provider/threads/thread/thread_loop/turn_evidence.rs) also blocks replay after the assistant has produced output.

After settlement, Harness sends a continuation with a fresh invocation and submission identity in the same exchange. The accepted [original input](provider-submissions.md) stays in history. The [retry schedule](../rust/crates/forge-harness/src/session/provider/retry.rs) allows five retries after the initial attempt, with minimum delays of 1, 5, 30, 60 and 300 seconds. A longer provider delay takes precedence.

## Allowlist

The adapters interpret native failures differently. Their decisions allow Harness to consider a continuation. Harness still checks whether repeating the work is safe.

- [Codex](../rust/crates/forge-provider-codex/src/events/retry.rs) recognizes `serverOverloaded` and HTTP connection, response stream connection or disconnection failures with no status or status 408, 500, 502, 503 or 504. The [turn handler](../rust/crates/forge-provider-codex/src/provider/turn.rs) also rejects replay after sensitive activity.
- [Claude Code](../rust/crates/forge-provider-claude/src/thread_events/frames/decode.rs) handles a CLI result with subtype `success` and `is_error` set as a failed turn. A missing API status or status 400, 401, 403 or 404 denies retry. Other reported statuses allow it, including 429.
- Copilot and Antigravity do not issue this explicit retry authorization. A provider's internal retry can occur independently of Harness.

## Diagnostics

The session tracks the remaining delay. History retains schedule changes under the original attempt. Once the budget is exhausted or an attempt becomes ineligible, the last failure supplies the explanation. An earlier message cannot fill a missing final explanation.
