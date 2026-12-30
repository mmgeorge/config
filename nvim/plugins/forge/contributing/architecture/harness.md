# Harness sessions and tasks

Harness runs sessions and records their history in the Rust host. Neovim sends user actions and displays session state. A session can outlive its editor view, so reopening the view does not replay submitted work.

## Process and session ownership

`HarnessService` owns the open sessions, stopped epochs and saved timelines for one host. Initialization supplies a workspace to the service when the client first opens a session. Each opening has one `Session` with an inbox sender, provider startup jobs and a join handle for its worker. The worker owns the inbox receiver and the mutable execution state. Closing the inbox starts collection of outstanding work. [Harness service](../../rust/crates/forge-harness/src/harness/sessions.rs) · [Session loop](../../rust/crates/forge-harness/src/session/run.rs)

A **task** can span several exchanges and retains its workflow phase independently of the current turn. An **exchange** groups the initial request with the provider turns, tool activity and follow-up work it causes. A **turn** is one provider invocation. The session advances an exchange in three stages.

- **Opening** closes a previous exchange when necessary, stages the prompt and starts its checkpoint. The session opens the provider thread and binds the tools before dispatch. [Open](../../rust/crates/forge-harness/src/session/exchange/start.rs)
- **Running** keeps one `Turn`, which owns the provider call along with its retries, steering, interrupt and late results. [Turn](../../rust/crates/forge-harness/src/session/exchange/turn.rs)
- **Finishing** records the report, accounts for required questions and checks, then decides whether to continue, wait or close. When closing, the session collects the final checkpoint and acknowledges the turn. A failed opening and a failed turn share the same failure path. [Finish](../../rust/crates/forge-harness/src/session/exchange/finish_turn.rs) · [End input](../../rust/crates/forge-harness/src/session/exchange/end_input.rs)

The loop applies provider activity and worker results to its `Execution` state. For example, Git captures the workspace while the loop can still accept commands and apply earlier provider events. `ActiveExchange` keeps the exchange record across turns. `ExchangeJobs` tracks independent jobs and keeps editor writes in order. [Exchange updates](../../rust/crates/forge-harness/src/session/exchange.rs) · [Active exchange](../../rust/crates/forge-harness/src/session/exchange/active_exchange.rs) · [Exchange jobs](../../rust/crates/forge-harness/src/session/exchange/jobs.rs)

The session builds a request from the input and settings. The live prompt adds tool access and any handoff from a fork. Retries keep those resources with the prompt. Tool callbacks share one copy of the task, including the accepted design during implementation. A child can inherit the parent's workspace permissions. Task writes require authorization for the task itself. [Request settings](../../rust/crates/forge-harness/src/session/provider/request.rs) · [Prompt](../../rust/crates/forge-harness/src/session/provider/prompt.rs) · [Prompt startup](../../rust/crates/forge-harness/src/session/exchange/start/provider_prompt.rs) · [Tool access](../../rust/crates/forge-harness/src/session/tools.rs)

The [shared errors](../../rust/crates/forge-harness/src/error.rs) describe failures that callers need to distinguish for recovery or an editor reply. Their definitions are independent of the running session. For example, a failed provider restart can mark a session unavailable even when a caller adds context to the error. The host uses the same request code in both cases. Provider diagnostics stop at the public message so private transport details stay out of the reply.

Harness registers each runtime method with its session access and ordering policy. Saved-history reads can go directly to a reader. An ordered operation reserves its place before session lookup and releases its turn after admission. The session retains command results by ID for the lifetime of the opening. Identical retries can join admitted work or read its result, and conflicting reuse fails. The loop schedules commands in admission order with an exception for a Stop that targets current work. [Harness registration](../../rust/crates/forge-harness/src/harness/sessions.rs) · [Request ordering](../../rust/crates/forge-harness/src/harness/sessions/request_queue.rs) · [Scheduling](../../rust/crates/forge-harness/src/session/run/scheduling.rs)

The session and its loop share concrete components through `SessionState`. The timeline, input queue and committed task state have their own synchronization, so transcript reads and command admission can proceed while the provider is busy. The input queue owns both editable drafts and pending provider inputs. Workers retain the pieces of state their jobs need. The loop uses a weak reference to submit internal commands without keeping its own inbox open. [Session opening](../../rust/crates/forge-harness/src/session/open.rs) · [Shared state](../../rust/crates/forge-harness/src/session/state.rs) · [Session loop](../../rust/crates/forge-harness/src/session/run.rs)

Each session opening creates a draft queue, pending provider inputs, command records and plan stores. Draft edits and new pending provider inputs wake the same loop. Command records retain admissions and results for that opening. The workspace runtime shares permissions and language request processing. Each session owns its language-service preference and its generation. Changing the preference or retiring the session invalidates scopes created with the old preference. [Command records](../../rust/crates/forge-harness/src/session/command_records.rs) · [Language service](../../rust/crates/forge-harness/src/session/tools/lsp/service.rs)

The session output accepts typed input, question and check changes for delivery. It accepts related check events in order under one lock and keys question updates by revision or operation so a producer can retry delivery. Operation streams still carry updates that the loop must apply before a producer can continue.

The session sends snapshots and changes through its attached connection writer. When the loop exits, it releases the writer and any blocked send and invalidates outstanding reconnect reservations, even if a session handle is still held. A replacement session starts a new event epoch so Neovim can discard updates from the previous one. [Session output](../../rust/crates/forge-harness/src/session/output.rs) · [Reconnect](host-and-protocol.md#session-events-and-reconnect)

History reads a session record from the `session` row. Session details include effective settings, which hold the values applied to execution. Portable settings hold optional user overrides, including the distinction between an unset value and an explicit choice. `CommittedSession` shares one current task with history handles. It retains the original task JSON for conditional writes. Editor replies combine details and the current task into a flat record. [Session record and settings](../../rust/crates/forge-harness/src/session/record.rs) · [Committed state](../../rust/crates/forge-harness/src/history/live_session.rs)

History validates the task selection and publishes the updated task after its save commits. A task-only edit updates the task column. A compound action can also write a command result, plan decision or checkpoint in the same transaction. A settings save leaves the task column alone. Exchanges have their own rows linked by session ID. [Task selection](../../rust/crates/forge-harness/src/task_selection.rs) · [Task commits](../../rust/crates/forge-harness/src/history/task.rs)

An interactive open reserves the document and view identities in Neovim. The host starts the provider and prepares the transcript concurrently. The reply includes the document, input queue and event cursor, so the editor can attach without fetching them again. Readiness can arrive in that reply or in a later event. Neovim checks both the opening request and the event epoch before applying it.

Discussion links resume the session by ID. The editor releases an attachment if the opening is superseded or the reply fails validation. Once the view owns the transcript, the editor looks for the selected message in its rendered blocks. A streaming answer can appear there before it reaches saved history. A missing row leaves the session open.

Neovim's session navigation opens the selected session. Session synchronization attaches the transcript and composer and applies snapshots and events. The Harness entry point supplies bindings for a live view and for a composer waiting for a session. [Session navigation](../../lua/forge/views/harness/session_navigation.lua) · [Session synchronization](../../lua/forge/views/harness/session_sync.lua)

Harness keeps a new interactive session in memory until it accepts the provider's thread. It saves the session with its native identity before sending queued input to the provider. A failed launch leaves the draft with the live session and creates no empty entry in the catalog.

A fork reserves a separate session. It starts with a permission policy resolved from the destination settings. Ordinary forks and asides ask the provider to copy its latest available thread state when it supports live forks. The source session can keep running during that copy. A provider that supports only checkpoint forks needs a completed checkpoint. Historical forks always use the selected checkpoint. [Access and approval](permissions.md#access-and-approval)

Attached editors can queue input during the copy. Other callers wait until Harness accepts the copied thread and saves the fork. A failed copy or thread open leaves no saved fork.

Worktree, Repo and All filter the session catalog. Previewing a session leaves its lease and workspace untouched. An explicit resume acquires the session lease before changing the saved workspace. Implicit lookups, including messages from another session, cannot move the session. An unfinished file restore must be recovered in its original checkout first.

The reopened session uses the destination's settings, check definitions and language services. It keeps the saved exchange history and native thread identity. The first provider turn tells the provider that the workspace changed. A move outside the recorded repository detaches the active task so that earlier instructions cannot authorize work in an unrelated project.

The worktree command releases the original session before asking the isolated
Utility provider for a branch name. Status owns checkout creation and setup.
Only the final launch differs from an interactive open. WezTerm skips the
workspace switch, and the new editor claims a private one-use prompt file
instead of starting a fresh chat. It verifies the checkout and session before
submitting through the composer. The source waits for the input response,
not just the pane ID, and never retries an unconfirmed submission automatically.

Issue actions use the same one-use file to start a new interactive session. On UI attachment, Neovim records its process ID and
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

The editable queue owns user drafts and queued compaction. It orders drafts, tracks edit reservations and records the pause revision a composer command expects after Stop. A queued direct prompt has preference at selection. The locked claim rechecks its revision, reservation and eligible predecessors. A failed or reserved draft can hold later work until the user acts. Steering uses a separate selection for the current receiver. [Draft selection](../../rust/crates/forge-harness/src/session/input/readiness.rs) · [Claims and edits](../../rust/crates/forge-harness/src/session/input/queue.rs)

Targeted clarifications leave through the question path before draft intake. The question service decides whether a required question or a committed reply blocks task work. It stages reply additions and invalidated batches with the edit, then publishes them after the operation commits. A pause in the composer queue can hold a draft while the loop still admits a required reply. The loop selects direct task work from committed task state and check results from the pending provider inputs, and rechecks their ownership before a send. [Question decisions](../../rust/crates/forge-harness/src/session/questions.rs) · [Message selection](../../rust/crates/forge-harness/src/session/run/messages.rs)

The provider slot admits one root turn at a time. The submission store tracks preparation, handoff, acceptance and consumption separately from the editable queue. Session matches consumption to the thread and attempt before releasing an input and staging its history rows. Closing a transcript leaves this work running. Session retirement closes the draft queue and its pending provider inputs. History retains the accepted exchanges, receipts and prompts. [Dispatch](../../rust/crates/forge-harness/src/session/input/send.rs) · [Input confirmation](../../rust/crates/forge-harness/src/session/provider_events/turn_inputs.rs)

[Provider adapters](providers.md) declare how configuration changes affect a binding. The configuration handler decodes both local and native changes. Local settings can take effect immediately. When a change needs an idle binding, the session pauses the turn, applies the change and resumes the exchange if it is still current. [Session commands](../../rust/crates/forge-harness/src/session/turn_command.rs) · [Configuration handler](../../rust/crates/forge-harness/src/harness/sessions/configuration.rs)

Each provider invocation receives a fixed list of tools. When check-editing permission changes, the session interrupts the active invocation and resumes the same exchange with updated permissions and tools. The provider thread and running checks continue across that change.

When the user sets a goal during chat or replaces a running goal, the session can ask the provider to finish its current step. The provider needs steering support and available capacity to receive that request. Steering uses the tracked input submission, including any attachments, to prepare the native request. The request to wrap up expires with the old turn and stays out of the transcript. The new goal starts from its committed task instruction, even if the wrap-up request fails. [Goal input](../../rust/crates/forge-harness/src/session/task_command/input.rs) · [Steering](../../rust/crates/forge-harness/src/session/provider/steering.rs)

The [composer](../../lua/forge/views/harness/prompt_history.lua) reads authored prompts from the host by cursor. It keeps the draft the user was editing and ignores late replies if the user edits the draft or switches sessions.

## Exchanges and cancellation

The session collects the provider result, admitted callbacks and [project checks](project-checks.md). Checks and native children can run concurrently. The provider delivers [child](child-agents.md) results within its own thread, and the session attaches their activity to the originating exchange. A required question, an answer still waiting to reach the provider or a pending check result can keep the exchange open after the turn ends. [Exchange finish](../../rust/crates/forge-harness/src/session/exchange/finish_turn.rs)

Each provider event updates the root or child record it belongs to. An open transcript renders from those records. Incoming text can share a document update. Approval, question and handoff events have separate ordering requirements. [Live updates](timeline.md#live-updates)

**Stop** first checks the selected operation and invocation, resolves the affected input and records the cancellation. The session publishes the result immediately. It can accept another prompt while the provider, callbacks and checks finish. A failure during opening or execution has its own cleanup path. [Stop](../../rust/crates/forge-harness/src/session/run/stop.rs) · [Pause and collection](../../rust/crates/forge-harness/src/session/turn_stop.rs) · [Late results](../../rust/crates/forge-harness/src/session/turn_stop/stopped_work.rs)

The session keeps the stopped invocation's identity until collection finishes. The provider thread queues its terminal event before releasing the exchange, so the session can save a late rewind checkpoint against the correct turn. The Stop that recorded the cancellation owns the closing workspace capture. Another Stop can return while Git is busy. Execution waits for the capture and any required cleanup. A failed or unanswered interrupt can retire the addressed binding. [Stop request](../../rust/crates/forge-harness/src/harness/sessions/cancellation.rs) · [Interrupt](../../rust/crates/forge-harness/src/session/turn_interrupt.rs) · [Input cleanup](../../rust/crates/forge-harness/src/session/run/ended_input.rs) · [Provider output order](../../rust/crates/forge-harness/src/session/provider/threads/thread/thread_loop.rs)

Commands and queued messages use `TurnChange` for settings, pauses and manual compaction. The session checks capabilities before interrupting a turn and revalidates settings against the state that remains after a pause. Each caller decides what to send next. A queued message can supply the next prompt. A command can resume the interrupted exchange or replace its turn with pending steering. [Shared changes](../../rust/crates/forge-harness/src/session/turn_change.rs) · [Queued messages](../../rust/crates/forge-harness/src/session/input/send/prepare.rs) · [Turn commands](../../rust/crates/forge-harness/src/session/turn_command.rs)

`TurnInterrupt` sends every turn interrupt, whether the user stopped the turn or Forge ended it. It warns after five seconds, and it closes the provider thread when the provider refuses the interrupt or leaves it unanswered for twenty. A turn that failed for another reason keeps that error as its primary cause and records the interrupt's failure beside it. If the user presses Stop while Forge waits on its own interrupt, that wait ends at once and Stop's interrupt takes over. [Interrupt](../../rust/crates/forge-harness/src/session/turn_interrupt.rs) · [Failed input](../../rust/crates/forge-harness/src/session/exchange/end_input.rs)

### Execution recovery

A failed turn can leave the provider usable. If the session has to collect or replace the provider, it pauses new work. Recovery preserves failed exchange outcomes. When the session loop exits, select the session in `/sessions` and press Enter to reopen it. The previous loop must finish releasing its resources first.

The registry tracks each shared CLI process separately. If the process exits, the registry stops new work, notifies its sessions and collects the process tree once. Eligible sessions share a replacement and resume their own native histories. A late report from the previous process cannot retire its replacement.

When Harness receives a binding loss notification, it uses the same recovery state machine as for execution failures. The old binding stops admitting work immediately. The session settles the active exchange with the evidence already captured, including partial output, tool results, workspace changes and checkpoints. It keeps a known terminal outcome. An exchange without evidence that the turn finished settles as interrupted once the instance is collected. A confirmed end with an indeterminate result is an unknown outcome. Explicit session closure, unavailable storage and unconfirmed required host cleanup keep automatic reopening blocked.

When a new input operation needs a recovered provider event stream, the host queues recovery before the input command. The loop can accept and retain the input while recovery runs. It schedules a send when the provider is ready and the session's admission conditions allow it. The session matches send results to the original submission and attempt. After reopening an eligible session, Harness resumes queued input and can return input proved unconsumed to the queue where the workflow supports it. Acceptance still requires evidence from the original attempt. For workspace changes, recovery needs the result of the original operation and its required acknowledgement. [Input admission](../../rust/crates/forge-harness/src/harness/sessions/session.rs) · [Send readiness](../../rust/crates/forge-harness/src/session/run/messages.rs)

Harness cancels pending approvals when it revokes the provider's access to the session. It checks that each callback still has permission before applying the decision. A denial ends the request. After a provider loses access, protected work can resume once the policy and callback registration are valid again. See [Approvals](permissions.md).

The session can resume once Harness verifies the condition for the failed operation.

| Operation | Missing guarantee | Evidence needed to continue |
| --- | --- | --- |
| [Message selection](../../rust/crates/forge-harness/src/session/run/messages.rs) and [input results](../../rust/crates/forge-harness/src/session/run/handlers/input.rs) | The live input queue, provider attempt and saved receipt may disagree. | Exact submission and attempt evidence, plus a saved outcome for accepted work. |
| [Exchange result](../../rust/crates/forge-harness/src/session/run/handlers/exchange.rs), [Stop and rollback collection](../../rust/crates/forge-harness/src/session/run/handlers/stop.rs) | Required records or settlement may be missing, or rollback may have committed only part of a change. | Commit the required records and account for callbacks and retained work. For rollback, the provider thread, saved history and selected workspace restore agree. |
| [Catalog construction after a configuration change](../../rust/crates/forge-harness/src/session/run/handlers/command.rs) or [exchange result](../../rust/crates/forge-harness/src/session/run/handlers/exchange.rs) | The saved provider thread ID may be invalid. | The provider can reopen the correct thread using the saved ID. |
| [Command records](../../rust/crates/forge-harness/src/session/command_records.rs), [task commands](../../rust/crates/forge-harness/src/session/run/handlers/command.rs) and [session update](../../rust/crates/forge-harness/src/session/run/step.rs) | A command, task decision, deferred setting, question wait or required history write lacks a retained outcome. | A verified commit or rollback for the operation and any required result recoverable by the original identity. |
| [Ordered editor updates](../../rust/crates/forge-harness/src/session/output.rs) | The session could not accept a required update, such as an approval request. | Recover the original outcome and current session state before admitting conflicting work. |
| [Binding lifecycle and restart](../../rust/crates/forge-harness/src/session/run/handlers/restart.rs) | The old provider binding may still be running, its replacement may have failed to start, or cleanup may have left a host operation unfinished. | Harness has closed or retired the old binding, started a replacement and recovered the required host state. For an uncertain host operation, Harness must verify the original result separately. |

Harness logs failures sending advisory updates such as context usage. A failed required update in the session loop closes input admission. If a send may already have reached the wire, the writer keeps its event position and reconnect obtains a fresh snapshot. [Editor events](host-and-protocol.md#session-events-and-reconnect)

A failing check has its own result. If the worker exits unexpectedly, the check supervisor retains the run and scope until it confirms process collection. It can then release the run and wake work waiting on it. [Check supervisor](../../rust/crates/forge-harness/src/session/checks/supervisor.rs)

After a [startup failure](../../rust/crates/forge-harness/src/session/run.rs), Harness must register the session's checks and restore its task queue before accepting work. Shutdown, deletion and retirement after failure block new requests. Harness closes or retires the old binding and releases the session lease before another process takes over. See [provider recovery](providers.md#failure-messages-and-recovery).

## Tool execution deadlines

A provider can omit a tool's final result even if a retry succeeds. Harness keeps the attempts separate. If the provider confirms that the original attempt ended without a reliable result, Harness saves the tool or exchange as unknown along with any available output. An unknown turn pauses automatic retries and task progress. The user can send another prompt once Harness accounts for pending input and host operations.

The provider owns its execution limits. The check supervisor captures the configured execution deadline when a check starts. Pending approval requests retain their own deadline. [Checks](project-checks.md) · [Permissions](permissions.md)

When write access changes, Harness closes admission to new callbacks and drains accepted work before replacing the active scope. This barrier uses the original invocation and item identity. A successful retry cannot release another item's access. Historical timeout records remain readable in the timeline.

## Tasks and recovery

A task can be active, suspended or finished. Planning separates an editable draft from a submitted review. Implementation tracks execution and verification against an accepted plan. A goal retains its objective while work continues. Suspension preserves the phase, and the host derives the next action from committed task state.

A fresh opening loads the saved task and pauses it in memory if it was running. The opening gives the paused task a new live revision so a command from the previous opening cannot act on it. Attaching another view preserves the current state. The stored task and its revision change when the next task action commits. [Task state on open](../../rust/crates/forge-harness/src/history/live_session.rs)

The provider can request that a task finish. Harness records the turn's result against the task that authorized it before acting on the request. Exchange close decides whether the task completes, blocks or has a follow-up. A follow-up keeps the next provider instruction and its acceptance state with the task turn. The turn budget counts closed exchanges and consecutive exchanges without progress. Reaching either limit stops automatic follow-ups. Required questions and reviews can pause progress while keeping the task. The live session derives whether it awaits an answer from active exchange gates and the current plan. [Task close](../../rust/crates/forge-harness/src/session/tasks/close.rs) · [Turn budget](../../rust/crates/forge-harness/src/task/turn_budget.rs) · [Planning](planning.md)

## Durable storage

Exchange records describe turns, messages and tool edits. The `forge-history` crate owns the SQLite schema, stored records and history queries. Store handles for a canonical history root share its writer and can refer to the same committed task and question state. The writer grants leases in order and publishes transaction-dependent input changes after commit while it still holds the lease. Saved inspection can borrow a pooled read-only handle or open its own without starting a writer or provider. [Storage](../../rust/crates/forge-history/src/lib.rs) · [History root and writer](../../rust/crates/forge-harness/src/history/writer.rs) · [Read store](../../rust/crates/forge-harness/src/history/read_store.rs)

History locates and decodes saved plans from their persisted metadata and files. Live plan editing uses the session’s file store to prepare a revision, then publishes it with the task commit. Preparation checks the source and workspace before entering the mutation gate. The commit rechecks the prepared source under that gate. [Saved plan records](../../rust/crates/forge-harness/src/history/plan.rs) · [Plan submission](../../rust/crates/forge-harness/src/session/exchange/plan_submission.rs) · [Plan edit](../../rust/crates/forge-harness/src/session/plan_review.rs)

Versioned SQLite storage records sessions, exchanges, turns and their outcomes in WAL mode with `PRAGMA synchronous = NORMAL`. Ordinary streaming keeps persistence at the exchange boundaries.

- Admission commits the opening exchange and its summary row together. When the work uses an initial Git checkpoint, Harness saves it before releasing tools that depend on it. [Exchange writer](../../rust/crates/forge-harness/src/history/exchange/writes.rs) · [Initial checkpoint](../../rust/crates/forge-harness/src/session/exchange/opening_checkpoint.rs)
- Before starting a provider turn, Session resolves its prompt and input IDs using the submission it already holds. History records those IDs with the provider, requested effort and service tier, then returns a turn ID. Session combines it with the exchange and native thread IDs to scope the invocation. [Prompt startup](../../rust/crates/forge-harness/src/session/exchange/start/provider_prompt.rs) · [Turn writer](../../rust/crates/forge-harness/src/history/turn_start.rs)
- Streaming messages, tool updates and child activity update in-memory records.
- Settlement records the terminal exchange, root and child turns, messages, tools, summaries and any closing checkpoint in the closing transaction. [Settlement writer](../../rust/crates/forge-harness/src/history/settlement.rs)

Saved views read summaries first and load details on demand. The provider recovers its native thread. Git checkpoints record the workspace. If the host crashes before settlement, partial tool output and in-flight replies can be lost. On reopen, Harness marks unfinished exchanges without a running session as `Interrupted` and retains the opening prompt and initial Git checkpoint. It preserves acknowledged cancellations, skips incomplete tool calls and lets the user send the next prompt.

A session records its last workspace and, for Git, the identity of the common Git directory. Each exchange records its workspace and repository at admission so later session opens do not change its origin. Older exchange rows keep their origin unset when the history schema did not record it.

## Context and compaction

Compaction changes the context available to a provider while retaining the saved transcript. Harness tracks provider measurements separately from its transcript so an old context estimate cannot stand in for a measurement after compaction.

The `/compact` command requests a native compaction from a supporting provider. The session interrupts any active turn, sends the request and records the result, then resumes the interrupted turn. Running checks continue. The two-minute compaction deadline starts when the provider job starts. If the caller times out, the session keeps the attempt until it can record the provider’s result. [Compaction](../../rust/crates/forge-harness/src/session/compaction.rs)

Providers can also compact context during a turn and report the change to Harness. For Codex, the `async_compaction` launch option allows Codex to summarize context while work continues.

## Rollback

Rollback selects the last exchange to retain. Harness matches the saved history boundary to the provider's thread checkpoint. Restoring workspace files is a separate choice that requires a [workspace checkpoint](checkpoints.md). Keeping thread and file checkpoints separate allows an undo that preserves local edits.

The initial checkpoint gate refuses work that requires a baseline when capture fails. A missing closing checkpoint can leave workspace rollback unavailable for that exchange while Harness still records its outcome and task decision. A failed essential close or a partially applied rollback requires recovery before conflicting work can start.

A rollback that changes the conversation first collects the active turn. It has separate one-minute deadlines for obtaining exclusive provider access and for doing the rollback. A caller timeout leaves the session responsible for saving the result before another turn can use that provider. [Rollback work](../../rust/crates/forge-harness/src/session/rollback_job.rs)

## Embedded resources

The embedded Harness resolves checks, skills and permission rules from caller-supplied data. It shares parsing and policy evaluation with the live host. The live host additionally owns filesystem discovery, session leases, history and provider processes.
