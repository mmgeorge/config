# Project checks

A check belongs to the exchange that requested it. The supervisor owns admission, execution, cancellation and result collection. The exchange owner decides when the result can reach the provider and whether it satisfies a task obligation.

## Configuration and process ownership

A workspace's [check definitions](../../../docs/forge/checks.md) describe operations, selectors and the commands or built-in adapters that implement them. The catalog reads `.forge/checks.json` and falls back to the workspace's `.forge.json` when the dedicated file is absent. An admitted run retains its definition across later edits.

Configuration updates validate the saved revision under a workspace lock. This prevents one editor from silently overwriting another's changes. [Check editing permissions](permissions.md#check-editing) also cover managed helpers. Saving a definition starts no process.

## Explicit selection and execution

The selected operation and target determine what runs. Unsupported selections fail rather than expanding to a larger scope. A check in another workspace requires permission there and cannot satisfy verification for the requesting workspace.

Verification runs can share repository access. Preparation that edits sources requires exclusive access. Serial groups coordinate checks that contend for the same resource, such as Rust compilation. Managed child assignments and checks exclude one another within a session.

The supervisor records admission before launching work. Setup completes before the main command. Adapters interpret process output and exit status, retaining diagnostics, case outcomes and artifacts when available. Cancellation covers queued work and running processes. Collection completes before the supervisor releases the resources it owns.

## Result delivery

A failed command can produce an early finding while the rest of a run continues. Final collection commits the terminal state, structured evidence and pending delivery together. The exchange inbox retains the result until the provider confirms acceptance.

The live owner also serves captured output. Reopened history retains structured evidence even when the original capture is gone. Recovery marks unfinished runs interrupted and retains undelivered collected results without repeating the commands.

## Exchange completion

A provider turn can end before its checks finish. The [exchange](harness.md#exchanges-and-cancellation) stays open for collection, delivery and any follow-up work. The owner can steer results into an active turn or start another turn in the same exchange. This keeps a check and the response to its findings together in the [timeline](timeline.md).

Automatic verification considers saved results only when the captured inputs still match. An edit can invalidate earlier evidence even when the check name and selector are unchanged. Stop cancels outstanding work and prevents its late results from restarting the cancelled exchange.
