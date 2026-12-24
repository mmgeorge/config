# Harness sessions and tasks

Harness runs sessions and records their history in the Rust host. Neovim sends user actions and displays the host's published state. A session can outlive its editor view, so reopening the view does not replay submitted work.

## Process and session ownership

A **session** has its own settings, input and history. The registry keeps one handle per open session, with a sender and the task running `Session::run`. One editor connection can have several sessions open. Each loop handles queued requests, provider events and worker results. It can steer or stop a turn while a worker waits on the provider. Closing the session queue starts collection of outstanding work. [Session registry](../../rust/crates/forge-harness/src/harness/sessions/session_registry.rs) · [Session loop](../../rust/crates/forge-harness/src/session/run.rs)

The [scheduler](../../rust/crates/forge-harness/src/session/run/scheduling.rs) decides when to [start a turn](../../rust/crates/forge-harness/src/session/turn/start.rs), run a tool or restart the provider. `Session` holds the settings, active task access and exchange runtime. The running turn carries its provider invocation and shares the exchange record with the session timeline. The session keeps that exchange available between turns while it waits for input, checks or finalization. [Session](../../rust/crates/forge-harness/src/session.rs) · [Running turn](../../rust/crates/forge-harness/src/session/turn/running.rs) · [Active exchange](../../rust/crates/forge-harness/src/session/active_exchange.rs)

The session publishes snapshots and changes to the editor. A replacement session loop starts a new publication epoch. The editor uses that identity to discard late updates from the previous loop and refresh the timeline. [Timeline](timeline.md)

An interactive open reserves the document and view identities in Neovim. The host starts the provider and prepares the transcript concurrently. The reply includes the document, input queue and publication position, so the editor can attach without fetching them again. Readiness can arrive in that reply or in a later event. Neovim checks both the opening request and the publication epoch before applying it.

Discussion links resume the session by ID. The editor releases an attachment if the opening is superseded or the reply fails validation. Once the view owns the transcript, the editor looks for the selected message in its rendered blocks. A streaming answer can appear there before it reaches saved history. A missing row leaves the session open.

Neovim's session navigation opens the selected session. Session synchronization attaches the transcript and composer and applies snapshots and events. The Harness entry point supplies bindings for a live view and for a composer waiting for a session. [Session navigation](../../lua/forge/views/harness/session_navigation.lua) · [Session synchronization](../../lua/forge/views/harness/session_sync.lua)

Harness keeps a new interactive session in memory until it accepts the provider's thread. It saves the session with its native identity before sending queued input to the provider. A failed launch leaves the draft with the live session and creates no empty entry in the catalog.

A fork reserves a separate session. It starts with a permission policy resolved from the destination settings. Ordinary forks and asides ask the provider to copy its latest available thread state when it supports live forks. The source session can keep running during that copy. A provider that supports only checkpoint forks needs a completed checkpoint. Historical forks always use the selected checkpoint. [Access and approval](permissions.md#access-and-approval)

Attached editors can queue input during the copy. Other callers wait until Harness accepts the copied thread and saves the fork. A failed copy or thread open leaves no saved fork.

Worktree, Repo and All filter the session catalog. Previewing a session leaves its lease and workspace untouched. An explicit resume acquires the session lease before changing the saved workspace. Implicit lookups, including messages from another session, cannot move the session. An unfinished file restore must be recovered in its original checkout first.

The reopened session uses the destination's settings, check definitions and language services. It keeps the saved exchange history and native thread identity. The first foreground turn tells the provider that the workspace changed. A move outside the recorded repository detaches the active task so that earlier instructions cannot authorize work in an unrelated project.

The worktree command releases the original session before asking the isolated
Utility provider for a branch name. Status owns checkout creation and setup.
Only the final launch differs from an interactive open. WezTerm skips the
workspace switch, and the new editor claims a private one-use prompt file
instead of starting a fresh chat. It verifies the checkout and session before
submitting through the composer. The source waits for the input response,
not just the pane ID, and never retries an unconfirmed submission automatically.

Issue actions use the same one-use file but start a new session in
the foreground. On UI attachment, Neovim records its process ID and
existing RPC socket under its local WezTerm pane ID. For a running editor,
Forge activates the pane and sends only the receipt path and destination
identity over RPC. The receiver checks the pane, process and checkout
before opening a new tab. Both new and running editors check the session
workspace before submitting the prompt. They acknowledge a queued prompt
through the receipt. If the running editor has no registration, Forge stops
without starting a competing editor.

### Aside sessions

An aside has its own session and access policy. It can inspect permitted history and send a message to its origin through the origin's normal input queue. Reading the origin's history grants no permission to run tools there.

## Input queue

An **exchange** groups the initial request with the provider turns, tool activity and follow-up work it causes. A **turn** is one provider invocation. A **task** can span several exchanges and retains its workflow phase independently of the current turn.

Queued input waits for an exchange boundary. Steering targets the current exchange and can reach a running turn or start a continuation. The request handler sends a typed command through `SessionQueue`. The input queue keeps pending input and its revision, and command records track request identities and outcomes. Unsent work and Status and discussion reservations live with the session, so views can detach and reconnect without replacing them. [Session queue](../../rust/crates/forge-harness/src/session/session_queue.rs) · [Pending input](../../rust/crates/forge-harness/src/session/input/queue.rs) · [Command records](../../rust/crates/forge-harness/src/session/command_records.rs)

The session claims a message and chooses a new turn, steering or a wait. Deferred check results can use the same paths. The provider slot limits the session to one foreground turn. An input submission tracks native acceptance and consumption for the original attempt. When confirmation depends on seeing the input in the exchange, that update releases the queued copy even if no transcript is open. Closing Neovim retires the live session queue and drops queued work. Prompts remain available for recall, and history retains accepted exchanges and their receipts. [Message selection](../../rust/crates/forge-harness/src/session/run/messages.rs) · [Input submissions](../../rust/crates/forge-harness/src/session/input/submissions.rs)

[Provider adapters](providers.md) declare how configuration changes affect a binding. Local settings can take effect immediately. Other changes need an idle binding or a restart. The session coordinates that transition with ongoing work so a replacement cannot take over an unfinished invocation.

Each provider invocation receives a fixed list of tools. When check-editing permission changes, the session interrupts the active invocation and resumes the same exchange with updated permissions and tools. The provider thread and running checks continue across that change.

When a task changes during a running turn, the [task command](../../rust/crates/forge-harness/src/session/task_command.rs) queues its first input for the next exchange. The session can also [notify the current turn](../../rust/crates/forge-harness/src/session/run/handlers/command.rs) if the provider supports steering and has capacity. The task stays queued even if the notice cannot be delivered.

The [composer](../../lua/forge/views/harness/prompt_history.lua) reads authored prompts from the host by cursor. It keeps the draft the user was editing and ignores late replies if the user edits the draft or switches sessions.

## Exchanges and cancellation

The session collects the provider result, admitted callbacks and [project checks](project-checks.md). Checks can run alongside native agents in either launch order. The provider delivers [native child](child-agents.md) results within its own thread. Harness attaches child activity to the originating exchange without injecting a second answer. An exchange can remain open after the provider turn ends while checks finish and their results reach the parent.

During a running exchange, the session applies each observation to its owning root or child record. An open transcript renders from those records. Streaming observations can share a document wake, while the session preserves the order of required events such as approvals, questions and settlement. [Live updates](timeline.md#live-updates)

The host turns Stop into a typed command bound to the turn or idle state the editor selected. It acknowledges cancellation and clears the working status while the previous invocation still owns cleanup. A new request can appear as working before it acquires those resources. The provider owns interruption of its commands, and Harness keeps the original invocation identity until host release and settlement. Late native item events for a settled invocation are discarded. A failed or unanswered interrupt can retire the addressed binding. A failed required host settlement blocks execution even after the provider answers. [Stop request](../../rust/crates/forge-harness/src/harness/sessions/cancellation.rs) · [Exchange stop](../../rust/crates/forge-harness/src/session/exchange_stop.rs)

### Execution recovery

A failed turn can leave the provider usable. If the session has to collect or replace the provider, it pauses new work. Recovery preserves failed exchange outcomes. When the session loop exits, select the session in `/sessions` and press Enter to reopen it. The previous loop must finish releasing its resources first.

The registry tracks each shared CLI process separately. If the process exits, the registry stops new work, notifies its sessions and collects the process tree once. Eligible sessions share a replacement and resume their own native histories. A late report from the previous process cannot retire its replacement.

When Harness receives a binding loss notification, it uses the same recovery state machine as for execution failures. The old binding stops admitting work immediately. The session settles the active exchange with the evidence already captured, including partial output, tool results, workspace changes and checkpoints. It keeps a known terminal outcome. An exchange without evidence that the turn finished settles as interrupted once the instance is collected. A confirmed end with an indeterminate result is an unknown outcome. Explicit session closure, unavailable storage and unconfirmed required host cleanup keep automatic reopening blocked.

The session matches the provider’s send result to the original submission and attempt. After reopening an eligible session, Harness resumes queued input and can return input proved unconsumed to the queue where the workflow supports it. Accepted input remains consumed. Loss of the event stream supplies no evidence about acceptance. For workspace changes, recovery needs the result of the original operation and its required acknowledgement. Repeating a send or mutation cannot establish what the first attempt did.

Harness cancels pending approvals when it revokes the provider's access to the session. It checks that each callback still has permission before applying the decision. A denial ends the request. After a provider loses access, protected work can resume once the policy and callback registration are valid again. See [Approvals](permissions.md).

The session can resume once Harness verifies the condition for the failed operation.

| Operation | Missing guarantee | Evidence needed to continue |
| --- | --- | --- |
| [Message selection](../../rust/crates/forge-harness/src/session/run/messages.rs) and [input results](../../rust/crates/forge-harness/src/session/run/handlers/input.rs) | The live input queue, provider attempt and saved receipt may disagree. | Exact submission and attempt evidence, plus a saved outcome for accepted work. |
| [Foreground result](../../rust/crates/forge-harness/src/session/run/handlers/turn.rs), [Stop and rollback collection](../../rust/crates/forge-harness/src/session/run/handlers/stop.rs) | Required records or settlement may be missing, or rollback may have committed only part of a change. | Commit the required records and account for callbacks and retained work. For rollback, the provider thread, saved history and selected workspace restore agree. |
| [Catalog construction after a configuration change](../../rust/crates/forge-harness/src/session/run/handlers/command.rs) or [foreground result](../../rust/crates/forge-harness/src/session/run/handlers/turn.rs) | The saved provider thread ID may be invalid. | The provider can reopen the correct thread using the saved ID. |
| [Command records](../../rust/crates/forge-harness/src/session/command_records.rs), [task commands](../../rust/crates/forge-harness/src/session/run/handlers/command.rs) and [session update](../../rust/crates/forge-harness/src/session/run/step.rs) | A command, task decision, deferred setting, question wait or required history write lacks a retained outcome. | A verified commit or rollback for the operation and any required result recoverable by the original identity. |
| [Publication retry](../../rust/crates/forge-harness/src/session/run/step.rs), [deferred events](../../rust/crates/forge-harness/src/session/run.rs) and [check scheduling](../../rust/crates/forge-harness/src/session/run/handlers/checks.rs) | A required publication may be unavailable to its consumer. | Retain the original event or outcome with its ordering and identity intact. |
| [Binding lifecycle and restart](../../rust/crates/forge-harness/src/session/run/handlers/restart.rs) | The old provider binding may still be running, its replacement may have failed to start, or cleanup may have left a host operation unfinished. | Harness has closed or retired the old binding, started a replacement and recovered the required host state. For an uncertain host operation, Harness must verify the original result separately. |

Harness logs a failed [activity or document notification](../../rust/crates/forge-harness/src/session/publication.rs). The editor can get the current state on the next update or attach. The session keeps a separate queue for events that require ordered replay.

A failing check has its own result. If the worker exits unexpectedly, the check supervisor retains the run and scope until it confirms process collection. It can then release the run and wake work waiting on it. [Check supervisor](../../rust/crates/forge-harness/src/session/checks/supervisor.rs)

After a [startup failure](../../rust/crates/forge-harness/src/session/run.rs), Harness must register the session's checks and restore its task queue before accepting work. Shutdown, deletion and retirement after failure block new requests. Harness closes or retires the old binding and releases the session lease before another process takes over. See [provider recovery](providers.md#failure-messages-and-recovery).

## Tool execution deadlines

A provider can omit a tool's final result even if a retry succeeds. Harness keeps the attempts separate. If the provider confirms that the original attempt ended without a reliable result, Harness saves the tool or exchange as unknown along with any available output. An unknown turn pauses automatic retries and task progress. The user can send another prompt once Harness accounts for pending input and host operations.

The provider owns its execution limits. The check supervisor captures the configured execution deadline when a check starts. Pending approval requests retain their own deadline. [Checks](project-checks.md) · [Permissions](permissions.md)

When write access changes, Harness closes admission to new callbacks and drains accepted work before replacing the active scope. This barrier uses the original invocation and item identity. A successful retry cannot release another item's access. Historical timeout records remain readable in the timeline.

## Tasks and recovery

A task can be active, suspended or finished. Planning separates an editable draft from a submitted review. Implementation tracks execution and verification against an accepted plan. A goal retains its objective while work continues. Suspension preserves the phase, and the host derives the next action from committed task state.

A reopened session pauses a detached running task in memory and gives it a new revision. Session snapshots, task reads and plan acceptance use that state, so a reconnecting editor sees the paused task and acts on the current revision. The next committed task action writes the new state. [Task state on open](../../rust/crates/forge-harness/src/session/open.rs) · [Session cache](../../rust/crates/forge-harness/src/history/session_cache.rs)

The provider can request that a task finish. Harness records the turn's result against the task that authorized it before acting on the request. Exchange close decides whether the task completes, blocks or continues. A question or review can pause progress without relinquishing the task. [Task close](../../rust/crates/forge-harness/src/session/tasks/close.rs) · [Planning](planning.md)

## Durable storage

The session keeps live decisions in memory. Exchange records describe turns, messages and tool edits. History owns the SQLite schema, snapshots, write transactions and pruning. Saved inspection reads those records without opening a live session or launching a provider. [Exchange records](../../rust/crates/forge-exchange/src/lib.rs) · [History](../../rust/crates/forge-history/src/lib.rs)

Versioned SQLite storage records sessions, exchanges, turns and their outcomes in WAL mode with `PRAGMA synchronous = NORMAL`. Ordinary streaming keeps persistence at the exchange boundaries.

- Admission commits the opening exchange and its summary row together. When the work uses an initial Git checkpoint, Harness saves it before releasing tools that depend on it. [Exchange writer](../../rust/crates/forge-harness/src/history/exchange/writes.rs) · [Initial checkpoint](../../rust/crates/forge-harness/src/session/turn/opening_checkpoint.rs)
- Streaming messages, tool updates and child activity update in-memory records.
- Settlement records the terminal exchange, root and child turns, messages, tools, summaries and any closing checkpoint in the closing transaction. [Settlement writer](../../rust/crates/forge-harness/src/history/settlement.rs)

Saved views read summaries first and load details on demand. The provider recovers its native thread. Git checkpoints record the workspace. If the host crashes before settlement, partial tool output and in-flight replies can be lost. On reopen, Harness marks unfinished exchanges without a running session as `Interrupted` and retains the opening prompt and initial Git checkpoint. It preserves acknowledged cancellations, skips incomplete tool calls and lets the user send the next prompt.

A session records its last workspace and, for Git, the identity of the common Git directory. Each exchange records its workspace and repository at admission so later session opens do not change its origin. Older exchange rows keep their origin unset when the history schema did not record it.

## Context and compaction

Compaction changes the context available to a provider while retaining the saved transcript. Harness tracks provider measurements separately from its transcript so an old context estimate cannot stand in for a measurement after compaction.

The `/compact` command requests a native compaction from a supporting provider. The session collects any active work before starting the request and records the provider's result before restarting a turn that the command stopped. Providers can also compact context during a turn and report the change to Harness. For Codex, the `async_compaction` launch option allows Codex to summarize context while work continues.

## Rollback

Rollback selects the last exchange to retain. Harness matches the saved history boundary to the provider's thread checkpoint. Restoring workspace files is a separate choice that requires a [workspace checkpoint](checkpoints.md). Keeping thread and file checkpoints separate allows an undo that preserves local edits.

The initial checkpoint gate refuses work that requires a baseline when capture fails. A missing closing checkpoint can leave workspace rollback unavailable for that exchange while Harness still records its outcome and task decision. A failed essential close or a partially applied rollback requires recovery before conflicting work can start.

## Embedded resources

The embedded Harness resolves checks, skills and permission rules from caller-supplied data. It shares parsing and policy evaluation with the live host. The live host additionally owns filesystem discovery, session leases, history and provider processes.
