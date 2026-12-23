# Harness sessions and tasks

Harness coordinates conversations, provider execution and durable work in the Rust host. Neovim sends user actions and displays the host's published state. Keeping lifecycle decisions in one place lets a conversation survive the loss of its editor view without replaying a submitted operation.

## Process and session ownership

A **session** is a saved conversation with its own settings, input queue and history. A live owner holds the session lease and coordinates provider work. The host can serve multiple sessions in one Neovim process. The session registry retains a control handle with the owner lease, sender and runner task. One runner receives input, commands, provider events and worker completions across idle periods and successive exchanges. The runner can steer or stop while a worker waits on the provider. Closing the inbox starts collection of retained work. [Session registry](../../rust/crates/forge-harness/src/harness/sessions.rs) · [Session runner](../../rust/crates/forge-harness/src/session/runner.rs)

The owner publishes snapshots and changes to the editor. A replacement owner starts a new publication epoch. The editor uses that identity to discard late updates and refresh the [timeline](timeline.md) from the current owner.

An interactive open reserves the document and view identities in Neovim. The host starts the provider and prepares the transcript concurrently. The reply includes the document, input queue and publication position, so the editor can attach without fetching them again. Readiness can arrive in that reply or in a later event. Neovim checks both the opening request and the owner epoch before applying it.

Discussion links resume the session by ID. The editor releases an attachment if the opening is superseded or the reply fails validation. Once the view owns the transcript, the editor looks for the selected message in its rendered blocks. A streaming answer can appear there before it reaches saved history. A missing row leaves the session open.

In Neovim, [session navigation](../../lua/forge/views/harness/session_navigation.lua) chooses and opens the target. [Session synchronization](../../lua/forge/views/harness/session_sync.lua) attaches the transcript and composer and applies snapshots and owner events. The Harness entry point supplies bindings for a live view and for a composer waiting for a session.

For a new interactive conversation the owner keeps the reserved session in memory until it accepts the provider binding. It inserts the conversation with its native identity before releasing queued input. A failed launch leaves the draft with the live owner and creates no empty conversation in the catalog.

A fork reserves a separate owner for the child. The child starts with its own [permission policy](permissions.md#access-and-approval) resolved from destination settings. Ordinary forks and asides ask the provider to copy its latest available conversation state when the source binding supports live forks. The source owner can keep running during that copy. A provider that supports only checkpoint forks needs a completed checkpoint. Historical forks always use the selected checkpoint.

Attached editors can queue input during the copy. Other callers wait for the owner to accept the copied binding and commit the child. A failed copy or binding open leaves no saved child.

Worktree, Repo and All filter the session catalog. A preview never changes ownership. An explicit resume acquires the session lease before changing the saved workspace. Implicit lookups, including messages from another session, cannot move a conversation. An unfinished file restore must be recovered in its original checkout first.

The new owner uses the destination's settings, check definitions and language services. It keeps the conversation and native provider identity. The first foreground turn tells the provider that the workspace changed. A move outside the recorded repository detaches the active task so that earlier instructions cannot authorize work in an unrelated project.

The worktree command releases the original session before asking the isolated
Utility provider for a branch name. Status owns checkout creation and setup.
Only the final launch differs from an interactive open. WezTerm skips the
workspace switch, and the new editor claims a private one-use prompt file
instead of starting a fresh chat. It verifies the checkout and session before
submitting through the composer. The source waits for the input response,
not just the pane ID, and never retries an unconfirmed submission automatically.

Issue actions use the same one-use file but start a new conversation in
the foreground. On UI attachment, Neovim records its process ID and
existing RPC socket under its local WezTerm pane ID. For a running editor,
Forge activates the pane and sends only the receipt path and destination
identity over RPC. The receiver checks the pane, process and checkout
before opening a new tab. Both new and running editors check the session
workspace before submitting the prompt and acknowledge input admission
through the receipt. A missing registration stops delivery rather than
starting a competing editor.

### Aside sessions

An aside has its own conversation and access policy. It can inspect permitted history and send a message to its origin through the origin's normal input queue. Reading the origin's history grants no execution authority there.

## Input delivery

An **exchange** groups the initial request with the provider turns, tool activity and follow-up work it causes. A **turn** is one provider invocation. A **task** can span several exchanges and retains its workflow phase independently of the current turn.

Queued input waits for an exchange boundary. Steering targets the current exchange and can reach a running turn or start a continuation. Harness separates live queue acceptance from committed provider acceptance. Unsent work and Status and discussion reservations live on the session owner. A view can detach and reconnect without replacing that owner. Closing Neovim retires the owner’s inbox and drops queued work. Authored prompts remain available for recall, and accepted exchanges and their receipts remain in history. Late results publish only to their original owner while that exchange remains open. Pruning requires an idle state lease, so it cannot collect artifacts while a live queue can still use them.

The runner selects a message using the current session and queue state, then starts a turn, steers the current turn or waits for delivery to become possible. Deferred check results use the same delivery operations. The session's execution permit limits the runner to one staged turn. Several messages can still wait in the input queue. [Message delivery](../../rust/crates/forge-harness/src/session/runner/messages.rs) · [Runner state](../../rust/crates/forge-harness/src/session/runner/state.rs)

[Provider adapters](providers.md) declare how configuration changes affect a binding. Local settings can take effect immediately. Other changes need an idle binding or a restart. The owner coordinates that transition with ongoing work so a replacement cannot take over an unfinished invocation.

Each provider invocation receives a fixed list of tools. When check-editing permission changes, the owner interrupts the active invocation and resumes the same exchange with updated permissions and tools. The provider session and running checks continue across that change.

When a task changes during a running turn, the [task command](../../rust/crates/forge-harness/src/session/task_command.rs) queues its first input for the next exchange. The runner can also [notify the current turn](../../rust/crates/forge-harness/src/session/runner/handlers/command.rs) if the provider supports steering and has capacity. The task stays queued even if the notice cannot be delivered.

The [composer](../../lua/forge/views/harness/prompt_history.lua) reads authored prompts from the host by cursor. It keeps the draft the user was editing and ignores late replies if the user edits the draft or switches sessions.

## Exchanges and cancellation

The exchange owner collects provider completion, admitted callbacks and [project checks](project-checks.md). Checks can run alongside native agents in either launch order. The provider delivers [native child](child-agents.md) results inside its own conversation. Harness attaches observed activity to the originating exchange without injecting a second answer. An exchange can remain open after the provider turn ends while checks finish and their results reach the parent.

During a running exchange, the foreground loop applies provider observations to the root and observed child state in memory. It processes a batch until an interactive boundary such as root turn completion, an approval request, a question change or exchange settlement. Streaming observations can share a presentation wake. The runner preserves ordering for required session events.

Stop separates the user's decision from provider cleanup. The host acknowledges cancellation and clears the working status without waiting for collection. Once an exchange settles, Harness drops late native item events for that invocation and logs a debug trace entry instead of patching settled SQLite rows. A new request can appear as working while execution waits for the previous invocation to release its resources. The provider owns interruption of its commands. Harness times that native call separately from host release and settlement. A failed or unanswered interrupt can retire the addressed binding, while a failed required host settlement blocks execution even after the provider has answered.

### Execution recovery

A failed operation, an unusable provider binding and a closed session owner are distinct outcomes. A confirmed refusal or a failed turn can leave the binding usable. While collection or replacement is in progress, the owner fences execution admission. An exchange that failed stays failed after recovery. When the admission gate closes permanently, selecting the conversation in `/sessions` and pressing Enter requests a new owner. Reopening still depends on retirement of the old owner and on the state needed to continue.

The registry gives each shared CLI generation its own process scope. Session scopes still own conversation-specific work. A process monitor reports loss against the generation that started it. The registry fences that generation, notifies every bound owner and collects the process tree once. Eligible owners join one replacement acquisition and resume their own native histories. A late report from the previous process cannot retire its replacement.

When Harness receives a binding loss notification, it uses the same recovery state machine as for execution failures. The old binding stops admitting work immediately. The exchange owner settles the active exchange with the evidence already captured, including partial output, tool results, workspace effects and checkpoints. It keeps a known terminal outcome. An exchange without evidence that the turn finished settles as interrupted once the instance is collected. A confirmed end with an indeterminate result is an unknown outcome. Explicit session closure, unavailable storage and unconfirmed required host cleanup keep automatic reopening blocked.

The owner matches delivery evidence to the original submission and attempt. After reopening an eligible session, Harness resumes queued input and can return input proved unconsumed to the queue where the workflow supports it. Accepted input remains consumed. Loss of the event stream supplies no evidence about acceptance. For workspace effects, recovery needs the result of the original operation and its required acknowledgement. Repeating a send or mutation cannot establish what the first attempt did.

The permission coordinator cancels approvals owned by a retired authority. A callback must still have current authority when its decision is applied. An ordinary denial ends the request. Recovery from lost authority requires valid policy and callback ownership before protected work can continue. [Approval ownership](permissions.md) defines that boundary.

The owner can resume only after it establishes the guarantee required by the operation that failed.

| Owner path | Missing guarantee | Evidence needed to continue |
| --- | --- | --- |
| [Message delivery](../../rust/crates/forge-harness/src/session/runner/messages.rs) and [delivery collection](../../rust/crates/forge-harness/src/session/runner/handlers/input.rs) | The live input queue, provider attempt and committed receipt may disagree. | Exact submission and attempt evidence, plus a committed outcome for accepted work. |
| [Foreground completion](../../rust/crates/forge-harness/src/session/runner/handlers/turn.rs), [Stop and rollback collection](../../rust/crates/forge-harness/src/session/runner/handlers/stop.rs) | Required records or settlement may be missing, or rollback may have committed only part of a change. | Commit the required records and account for callbacks and retained work. For rollback, the provider conversation, saved history and selected workspace restore agree. |
| [Catalog construction after a configuration change](../../rust/crates/forge-harness/src/session/runner/handlers/command.rs) or [foreground completion](../../rust/crates/forge-harness/src/session/runner/handlers/turn.rs) | The saved native conversation identifier may be invalid. | The owner can resolve the saved identity to the conversation that owns the work. |
| [Command journal](../../rust/crates/forge-harness/src/session/queue.rs), [task commands](../../rust/crates/forge-harness/src/session/runner/handlers/command.rs) and [owner step](../../rust/crates/forge-harness/src/session/runner/step.rs) | A command, task decision, deferred setting, question wait or required history write lacks a retained outcome. | A verified commit or rollback for the owning operation, and any required result can be read or delivered by its original identity. |
| [Publication retry](../../rust/crates/forge-harness/src/session/runner/step.rs), [deferred events](../../rust/crates/forge-harness/src/session/runner.rs) and [check admission](../../rust/crates/forge-harness/src/session/runner/check_admission.rs) | A required publication may be unavailable to its consumer. | Retain the original event or outcome with its ordering and identity intact. |
| [Binding lifecycle and restart](../../rust/crates/forge-harness/src/session/runner/handlers/restart.rs) | The previous generation may still own work, the replacement may have failed to initialize, or essential host state may be unavailable. Failed host cleanup can also leave effects unconfirmed. | Collection or retirement of the previous generation, a ready replacement and available host state. Unconfirmed host effects require separate evidence about the original operation. |

Refreshable activity and document wakes use [observation publication](../../rust/crates/forge-harness/src/session/publication.rs). The owner logs publication failure on that path. The editor can pick up the current state on a later update or attach. Required ordered events retain their own publication path.

A failing check has its own result. If the worker exits unexpectedly, the [check owner](../../rust/crates/forge-harness/src/session/checks/owner.rs) retains the run and scope until the supervisor confirms process collection. Only then can the owner release the run and wake work waiting on it.

[Startup failure](../../rust/crates/forge-harness/src/session/runner.rs) leaves admission closed until a new owner installs check ownership and restores required task queue state. Explicit session shutdown, deletion and failed-owner retirement close the old gate as part of ending its lifetime. These paths collect or retire the old binding and release ownership before another owner takes over. [Provider recovery](providers.md#failure-messages-and-recovery) covers the binding side of this boundary.

## Tool execution deadlines

Provider activity can omit an item's completion even when a later retry succeeds. Harness keeps the two observations separate. When terminal evidence confirms execution ended without a reliable result, Harness can settle the tool or exchange as unknown. The outcome and any available output are saved with the exchange. An unknown turn leaves automatic retries and plan or goal advancement idle. The user can send another prompt once the required input receipts and host effects have settled.

The provider owns its execution limits. The check supervisor captures the configured execution deadline when a check starts. Pending approval requests retain their own deadline. [Checks](project-checks.md) · [Permissions](permissions.md)

When write access changes, Harness closes admission to new callbacks and drains accepted work before replacing the active scope. This barrier uses the original invocation and item identity. A successful retry cannot release another item's access. Historical timeout records remain readable in the timeline.

## Tasks and recovery

A task can be active, suspended or finished. Planning separates an editable draft from a submitted review. Implementation tracks execution and verification against an accepted plan. A goal retains its objective while work continues. Suspension preserves the phase, and the host derives the next action from committed task state.

A provider's completion request remains provisional until the turn settles and the host verifies the relevant task conditions. [Planning](planning.md) describes revision ownership and acceptance. A question or review can pause progress without relinquishing the task.

## Durable storage

The session keeps live decisions in memory. Exchange records describe turns, messages and tool edits. History owns the SQLite schema, snapshots, write transactions and pruning. Saved inspection reads those records without opening a live session or launching a provider. [Exchange records](../../rust/crates/forge-exchange/src/lib.rs) · [History](../../rust/crates/forge-history/src/lib.rs)

Versioned SQLite storage records sessions, exchanges, turns and their outcomes in WAL mode with `PRAGMA synchronous = NORMAL`. Persistence follows an observer model with writes only at exchange boundaries:

- **Exchange open:** Admission commits the `exchange` row, its partner `exchange_summary` row, and the initial Git checkpoint in one transaction.
- **Live execution:** Streaming deltas, tool updates, and observed child activity mutate in-memory state only, performing zero mid-exchange SQLite reads or writes.
- **Exchange settlement.** When an exchange reaches a terminal state, the settlement writer records root and observed child turns, messages, tools, summaries and the final checkpoint in one transaction. [Settlement writer](../../rust/crates/forge-harness/src/history/event_store/settlement.rs)

Saved views read summaries first and load addressed details on demand. Total crash recovery of mid-exchange history is not a goal. The native provider harness owns conversation execution and recovery, and Git checkpoints serve as the workspace source of truth. If the host crashes before settlement, partial tool output and in-flight responses are lost, and reopening the session marks any unfinished exchange without a live owner as `Interrupted` while retaining its opening prompt and initial Git checkpoint. Reopen distinguishes an acknowledged cancellation from an interrupted owner, skips replaying incomplete tool calls, and lets the user continue the session with the next prompt.

A session records its last workspace and, for Git, the identity of the common Git directory. Each exchange records its workspace and repository at admission so later session opens do not change its origin. Older exchange rows keep their origin unset when the history schema did not record it.

## Context and compaction

Compaction changes the context available to a provider while retaining Forge's saved conversation. Harness tracks provider measurements separately from its transcript so an old context estimate cannot stand in for a measurement after compaction.

The `/compact` command requests a native compaction from a supporting provider. The session owner collects any active work before starting the request and records the provider's result before restarting a turn that the command stopped. Providers can also compact context during their own execution and report the observed change to Harness. For Codex, the `async_compaction` launch option allows Codex to summarize context while work continues.

## Rollback

Rollback selects the last exchange to retain. Harness coordinates the saved history boundary with the provider's conversation checkpoint. Restoring workspace files is a separate choice that requires a [workspace checkpoint](checkpoints.md). Keeping the conversation and file boundaries distinct allows an undo that preserves local edits.

The initial checkpoint gate refuses work that requires a baseline when capture fails. A missing closing checkpoint can leave workspace rollback unavailable for that exchange while the owner still commits its outcome and task decision. A failed essential close or a partially applied rollback requires recovery before conflicting work can start.

## Embedded resources

The embedded Harness resolves checks, skills and permission rules from caller-supplied data. It shares parsing and policy evaluation with the live host. The live host additionally owns filesystem discovery, session leases, history and provider processes.
