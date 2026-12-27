# Project checks

A check belongs to the exchange that requested it. The supervisor owns admission, execution, cancellation and result collection. The exchange owner controls when the result reaches the provider.

The session owns the relationship between a check and its exchange. `forge-checks` selects the operation and binds the inputs for execution. `forge-check-adapters` interprets native command output and `forge-output` provides captured output shared with exchange tools. The session loop delivers collected check results alongside other exchange events. [Supervisor](../../rust/crates/forge-harness/src/session/checks/supervisor.rs) · [Check delivery](../../rust/crates/forge-harness/src/session/run/handlers/checks.rs)

## Configuration and process ownership

A workspace's [check definitions](../../docs/checks.md) describe operations, selectors and the commands or built-in adapters that implement them. The catalog reads `.forge/checks.toml`. An admitted run retains its definition across later edits.

Configuration updates validate the saved revision under a workspace lock. This prevents one editor from silently overwriting another's changes. [Check editing permissions](permissions.md#check-editing) also cover managed helpers. Saving a definition starts no process.

## Explicit selection and execution

The `check_run` tool starts a check. The caller names the check and selects its operation and target. Unsupported selections fail rather than expanding to a larger scope. The tool is available in chat and during plan implementation, and check setup and planning modes disable it. Cross-workspace runs require permission in the target workspace and are available outside Harness tasks.

`forge-checks` uses the same selection rules for validation and execution. For a cross-workspace request, the tool validates the operation and selector before asking for permission. This step needs no file reads or case discovery. The supervisor then binds the selection to command arguments or built-in adapter inputs. Before launch it resolves the working directory again and asks `forge-checks` to bind configured commands against the admitted definition. Changed arguments prevent launch. [Check selection](../../rust/crates/forge-checks/src/explicit.rs)

Verification runs can share repository access. Preparation that edits sources requires exclusive access among checks. Serial groups coordinate checks that contend for the same resource, such as Rust compilation.

Main can request a check during [native delegation](child-agents.md#provider-boundaries). A queued or running check never blocks an agent launch. Forge applies the provider's main-only tool isolation to calls independently of scheduling. A rejected child call creates no run. Concurrent edits may change the files a check reads, so results can become stale before delivery.

The supervisor records admission before launching work. Setup completes before the main command. Adapters interpret process output and exit status, retaining diagnostics, case outcomes and artifacts when available. Cancellation covers queued work and running processes. Collection completes before the supervisor releases the resources it owns.

The supervisor captures the execution timeout for new work. Later preference changes leave that deadline intact. A tool callback may return before a check ends. The [provider observation lifecycle](harness.md#tool-execution-deadlines) cannot cancel or extend that check.

## Result delivery

Each check run sends its exchange one result, once collection finishes. Results from separate runs arrive separately. Collection commits the terminal state and structured evidence before it queues the result. A run stopped by the user, or one whose exchange has already closed, keeps its evidence in history and queues nothing. The exchange inbox retains the result until the provider confirms acceptance.

The live owner also serves captured output. Reopened history retains structured evidence even when the original capture is gone. Recovery marks unfinished runs interrupted and retains undelivered collected results without repeating the commands.

## Exchange completion

A provider turn can end before its checks finish. The [exchange](harness.md#exchanges-and-cancellation) stays open for collection, delivery and any follow-up work. The owner can steer results into an active turn or start another turn in the same exchange. This keeps a check and the response to its findings together in the [timeline](timeline.md).

During plan implementation, the implementer requests checks and records their outcomes as evidence. Stop cancels outstanding work and prevents its late results from restarting the cancelled exchange.
