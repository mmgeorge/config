# Harness sessions and tasks

An agent session that loses a prompt, replays a write after a crash, or lets the editor guess its lifecycle state cannot be trusted with a repository. Harness therefore keeps sessions, exchanges, tasks, goals, and recovery state in Rust. Lua presents that state and captures explicit user intent, and it never decides a lifecycle transition itself.

This chapter covers the session lifecycle, from process ownership through input delivery, cancellation, and recovery. Read the related chapters for neighboring concerns:

| Concern | Chapter |
| --- | --- |
| Approvals, access scopes, and shell analysis | [Permissions](permissions.md) |
| Delegated child conversations and session inspection tools | [Child agents](child-agents.md) |
| Transcript rendering, status, and metrics | [Timeline and presentation](timeline.md) |
| Provider transports and capabilities | [Providers](providers.md) |
| Plans, review, and checks | [Planning](planning.md), [Plan review](plan-review.md), and [Project checks](project-checks.md) |

## Terms

A **session** is one durable conversation with its settings and history. An **exchange** covers one admitted request from admission to resolution. A **turn** is one host-admitted provider response cycle inside an exchange, identified before native acknowledgement, so an exchange can contain several turns. A **task** is the durable owner of a Plan, Implement, or Goal workflow in the session's `active_task` slot. Its `TaskId` survives Plan becoming Implement, while `TaskRevision` changes whenever control admission changes.

The exchange owner (`ExchangeDriver`) uses the following terms, each with one meaning. Code names and trace event names follow them, while stable failure codes such as `execution_collection_timeout` keep their original spellings, because the editor matches on them.

| Term | Meaning | Code |
| --- | --- | --- |
| Active turn | The turn that currently owns provider execution. | `ActiveTurn` |
| Queued turn | An admitted turn waiting for the active turn to finish. | `QueuedTurn` |
| Dispatch | Sending a turn's input to the provider. It ends when the provider reports the turn's native start after the adapter confirms the send, or is lost when the send ends without confirmation. | `TurnDispatch`, `DispatchStage` |
| Stop | User control that commits cancellation and retires execution, with cleanup owned separately. | `ExchangeDriver::commit_explicit_stop` |
| Internal transition | Collects a selected invocation before applying configuration, rollback, or shutdown. | `ExchangeStop`, `StopIntent` |
| Idle | No turn or stop is running. | `TurnStatus::Idle` |
| Restart | Replacing the provider session and initializing it again. | `ObservationRecovery` |
| Execution state | Whether the owner may start provider execution: ready, stopping for a transition, retiring after Stop, restarting, or failed. | `ExecutionState` |

`exchange/owner.rs` holds only the handle that callers use: `ExchangeOwner`, `QuestionEvents`, and the `OwnerEvent` messages they send. `exchange/driver.rs` holds `ExchangeDriver`, whose `run` loop is a fixed sequence of named phases in `exchange/driver/`: intake (`intake.rs`), publication, storage, and delivery bookkeeping (`step.rs`), the effect phase that starts admitted work (`step.rs`, `check_admission.rs`), and wake selection and application (`wake.rs`, with one handler file per wake family under `handlers/`). Every phase reads its decisions from `Admission::evaluate` and changes the execution state only through `ExecutionState`'s transition methods (`execution_state.rs`), so no phase keeps its own copy of a rule or pairs the execution fence by hand. `RunningTasks::is_idle` is the only definition of "no background job is running", which restarts, shutdown, and approval timeouts all wait on, and `ExchangeDriver::turn_status` is the only computation of the turn status that stops and steering read. One update step applies a bounded run of already ready wakes before its effect phase, so a burst of turn or child events does not interleave with half-applied commands. The run ends as soon as the owner inbox holds intent, and a step that received intent at its entry runs its effect phase before taking further ready events, so a command or status request waits for the event being applied rather than for the run; the inbox was once read only after the run, which held the agents picker's `Ctrl-X` for 742 ms of child events until the child had completed.

### Publication outbox

`SessionPublications` (`exchange/publication.rs`) commits every sequenced owner notification to `owner_publication` before any output, and offers rows strictly in sequence order, so a stale row offered out of turn would corrupt the editor's view of the epoch. Four rules keep the outbox from stalling, leaking, or pacing a stream by the disk:

- **Document wakes.** `document_changed` only tells the editor that a newer transcript revision exists, so it never enters `owner_publication` and carries no `_publication` sequence. `SessionPublications` keeps the newest wake in memory, overlaying each wake on the one it supersedes so a status field from the older wake survives. Delivery sends the wake once no unadmitted row and no reconnect response precedes it, and a direct sequenced send flushes it first. A wake lost with the process or a closed transport heals through the reconnect snapshot's `timeline_revision`. An in-memory flag records whether an unadmitted row can exist, so delivery opens no transaction while the outbox is drained.

- **Owner start.** `recover_interrupted_offers` reclassifies every unadmitted row from the earlier epoch, `pending` as well as `offering`, to `uncertain`. Live delivery never sends an uncertain row, so the previous epoch's timeline revisions cannot raise the editor's floor; the first reconnect page carries those rows and admits them.
- **Direct offers.** A direct send commits the row, hands it to the transport, and queues the `admitted` update as a write-behind command, so the send waits on one commit instead of three and writes no intermediate `offering` state. A crash before the queued update commits leaves the row `pending`, which the next owner start reclassifies as `uncertain` and the reconnect page then reconciles. An update that fails fences the session scope: `SessionPublications` refuses every later publication with `Unavailable` rather than send behind a row whose state it could not record.
- **Pruning.** Owner start and each confirmed reconnect page delete admitted history that no reader still needs. They keep every unadmitted row and everything after the first one, the highest sequence (sequence allocation and cursor validation read the maximum), rows after the confirmed page, and rows whose origin is a durable producer identity, which a retried producer finds instead of publishing again. A cursorless reconnect page starts after the admitted prefix, because a newly attached view adopts current state without replaying history; the response still echoes the caller's absent cursor as `after`.

The exchange driver owns each deferred update until the outbox accepts it.
The outbox encodes the producer event by reference inside the retention
transaction and keeps its original identity in recovery. A direct offer borrows
the retained payload while the transport adds the publication sequence to the
wire frame. The delivery worker and reconnect page move the records they own
into outbound payloads with the same sequence.

## Terminal task requests

`goal_complete`, `goal_blocked`, and `plan_complete` acknowledge intent during the current invocation. They leave the workflow unchanged while the provider delivers its final response. A host-owned terminal receipt binds intent to the dispatched task revision and invocation. The shared mutation seal closes new task mutations, native permission requests, check starts, and child work; read-only inspection, exact retries, final output, collection, and explicit cancellation remain available.

The finalizer requires normal native completion, successful collection, reconciled callbacks, current task authority, and current workflow evidence. It records Goal workspace evidence and any explicit terminal disposition in the task observation transaction. Automatic allowance accounting uses the later exchange close. A Goal completion that Harness cannot certify is refused, not failed: when another owner (typically a check run the model started and left collecting) holds the workspace reservation when the turn ends, the finalizer settles the request with an ordinary continuation decision. The goal stays active, the terminal receipt records that decision, and the continuation input carries a `GoalCompletionRefused` notice with the reason, so the model learns why on its next turn. The next goal continuation waits for its owning exchange to close. A direct user prompt can steer or start another turn while the check owner collects its result. A Goal or Implement task that becomes blocked or stalls records a `TaskAdvancement` row naming the cause and the `/task resume` and `/task clear` commands. While it stays blocked, `SessionPhase::blocked_by` replaces the idle phase with `SessionPhase::Blocked`, whose reason comes from `Task::blocked_cause`; both texts use `SuspensionReason::blocked_cause`, so the status split and the row name the same cause. Only an idle phase yields, so a stopping turn or queued input handing off to its turn keeps its own status. `SessionPhase::paused` follows the same rule for a paused task: only a phase in which nothing runs becomes `Paused`, so a turn that runs while its task is paused, such as an ordinary prompt in a session whose plan a restart paused, keeps `Working` with its clock and interrupt hint, and running children keep `WaitingForAgent`. Both status projections, `HarnessBroker::live_interaction_status` and the observation snapshot, name running children before they apply the pause, so they agree. A busy workspace still yields unprotected progress evidence, so the check result that is about to arrive starts the next turn instead of being retired with a failed exchange. Implement settlement commits conformance, the implementation report, and task retirement together. A stale completion receipt leaves the task available to continue under its current accepted revision. Goal receipts retain the committed projection so a lost publication acknowledgement can restore the effect ledger without replaying the task mutation.

Manual and automatic approval use the same Plan-to-Execute path. A ready approval records one reviewed revision and its execution choices, then waits outside the command lane for any planning response to settle. The timeline shows this wait. Cancellation, pause, replacement, and shutdown can supersede it. Idle approval uses the same commit path immediately. Approval never requests a provider stop. Source and review guards are checked again before installation; later edits require fresh approval.

A foreground that fails for any reason releases its host settlement fence once native cleanup and every publication job have joined. Nothing replays a failed foreground's host effects, and durable stores already hold whatever an interrupted effect committed, so a host effect left ambiguous or unpublished is reported as a secondary failure rather than retained. Retaining the fence would refuse every later prompt with "prior host settlement is still pending" until the editor restarted. When the broker reports a foreground failure, the task controller checks the turn's observation permit in the task transaction before failing a planning draft or pausing running work. If the task has since accepted a new amendment, the submitting turn's failure remains in the exchange and the pending entry can still run.

Uncommitted receipts recovered after an owner restart cannot stand in for collected native evidence. Recovery rejects their advancement and pauses only their original still-active task for explicit recovery. A committed receipt remains committed. Task recovery uses the admitted turn and its saved workflow evidence. A missing provider acknowledgement does not authorize another send. Opening a database checks its version and all required tables before session startup; an incomplete matching-version schema is rejected without repair. Owner startup failures retain their cause in unavailable activity and reject new prompts, and the UI displays that cause while preserving the draft. Leased cleanup skips and reports live owners and leaves persistent settings outside the cleanup scope.

## Process and session ownership

The `session.list` response includes artifact counts for both loaded and saved
sessions. The history store groups plan records by session in one SQLite query
and excludes cancelled, rejected, and unpublished plans, as the artifact list
does. The picker reads the counts without opening plan documents or requesting
each session's state.

The list also reports whether each session has an exchange, inherited history,
or a queued prompt. The history store checks indexed ownership without reading
exchange contents. `/sessions` uses this field to hide empty sessions in both
scopes.

The history store supplies `last_activity_at_ms` in `session.list`. It reads
the latest exchange closure through the session's exchange-close index and
uses the session's creation time when there is no closure.

The host stores session pin identities in user settings and includes pin
membership in `session.list`. Pinning does not load the selected session or
change its ownership. The picker orders pins within each active or inactive
section, then orders sessions within each group by descending activity time.

Archive membership uses its own key in the same settings store. Both session
list scopes return the membership flag. The session picker filters
on that flag when switching between unarchived and archived sessions.

`/sessions`, startup recovery, and provider switching share the session picker
layout, scopes, and commands. The picker passes the selected row, action, and
tab destination to its selection handler. Recovery supplies a preview-only
reason for sessions outside the starting provider or worktree. The provider
switch supplies a row filter for its destination provider and worktree.

Uppercase `S` in `/sessions` sends `session.stop` for the highlighted session.
The host closes that owner's input admission and reuses exchange shutdown to
collect the turn, child agents, and checks. Shutdown suspends the input queue
and keeps its saved entries. The host collects fork and provider startup work,
retires the native binding, and releases the lease before acknowledging the
stop. The controller registry fences the session ID against implicit opens
from late requests. Explicit resume loads a fresh controller from saved
history and clears the fence.

The broker runs once per Neovim process, inside the shared Forge host. `client.lua` owns the JSONL connection to that host. Session-scoped requests and events carry a session ID, so sessions run concurrently and there is no globally active session. Listing and previewing saved sessions use shared host services instead. A preview names only the timeline to read and does not resolve a controller for either the caller or the highlighted session. On the Lua side, `session.lua` keeps each session's transcript buffer, composer, windows, and subscriptions in `harness_by_id`.

The interactive host resolves each root session to its own provider. It creates a shared runtime for each provider on first use and reuses that runtime for roots on the same provider. A saved session supplies its provider from storage. `/new` inherits the source session's provider, and forks and asides stay on their source provider.

`/provider` opens a new chat or resumes a saved chat in the current tab. The activity and draft guard belongs to the source tab, so work in other tabs can continue on their own sessions. The source view stays in place while the destination provider opens. On success, the editor presents the destination and saves its provider as the startup default. On failure, the source view stays usable and the default stays as it was. `/sessions` resolves a saved chat through the same host using the chat's stored provider, with the startup default independent of that selection. The [timeline chapter](timeline.md) describes how the destination replaces the source once it renders.

Each session has a `SessionCoordinator`. Provider work needs its `ExecutionPermit`, while control commands and input admission do not, so one session never waits behind another's provider work and a busy session can still accept input. The permit lasts from request preparation through execution finalization and is released before the final response or input update publishes readiness. A delayed input snapshot must not leave the editor busy after native work has settled. The exchange owner serializes mutation commands and retains their asynchronous jobs, so dropping a request waiter cannot abandon cleanup or publish a later result out of order. Transport admission reserves capacity for control requests during saturation.

The controller publishes its initial snapshot and opens native history independently of inherited model validation. It captures the inherited tuning before opening and checks it against the opened binding's catalog, so launch, validation, and the model picker can share the provider's catalog. A failed open can fall back to workspace discovery. An unavailable model produces a diagnostic. Unsupported tuning falls back to advertised defaults when the inherited selection still matches the session, so a newer explicit edit wins over a late catalog reply.

`/new` and `:ForgeHarnessNew` open their tab before provider work finishes. `session_navigation.begin_new` binds the composer command set to that tab's composer at once, because creation can take seconds and keys typed there meanwhile would otherwise fall through to the user's own mappings; a submit before the session exists keeps the draft through `admit_composer_input`. The reply does not change the mode or focus of a composer the user is already in: `focus_state` leaves Insert mode only through the composer's entry guard when focus moves, and `/clear`, which keeps the focused composer, leaves Insert mode in `new_session` when it is submitted. A request the host refuses created no session, so `session_navigation.fail_pending` closes that tab with its buffers, mappings, and autocommands and reports the refusal in the view that issued the request. `/fork` and `/btw` open no tab until the host answers, because a refusal, such as a source with running children, would otherwise briefly draw a tab. `controller.fork_session` takes the command out of the composer with `composer_draft.take` and returns it on refusal; `session_navigation.open_fork` opens the accepted fork's tab under the child's id and focuses it only while the issuing view is still selected. `layout.rename_buffer` binds a placeholder-named view to its session without leaving the former name behind: Neovim keeps a renamed buffer's former name on a new unlisted buffer, which otherwise remained in `:ls!` for every `/new` and startup view. A tab whose session a switch is moving into another tab keeps the session's label until it closes, because `tabline` also resolves a tab by the transcript buffer a visible window in it shows. `:ForgeHarness` focuses its existing panes or opens them in a new tab. `/clear` replaces the session in the current Harness panes after creation succeeds. A fork first persists the child with its source session and selected native turn or checkpoint. The child shows its own timeline while it waits for native readiness. Provider preparation then runs outside the parent's lock, so a slow fork cannot stall the parent. A prompt sent early waits only on that child's fork gate. While the child reads `preparing`, `SessionPhase::preparing_fork` replaces its idle phase with `PreparingFork`, so the status split names the copy that the waiting prompt's `[submitting]` entry depends on; a retry that reopens a failed fork and the outcome of every attempt redraw that status through `HarnessBroker::provider_fork_status_events`, because they change only the session record and no exchange publication follows them. The host registers the gate before it opens the child and starts the fork task before it sends the response or `session_created`, so a failed delivery cannot leave the gate pending; the task holds its outcome event until that announcement finishes, which keeps the outcome after it. A `preparing` child with no gate belongs to a fork that a previous host quit or that failed before its task started, so resolving it records the fork as failed. The child starts with its own task, question, and agent state.

`/fork-at` selects a settled turn within an exchange for the provider cutoff.
The request carries the exchange and turn identities. The history writer verifies
that the exact turn is visible within the exchange and verifies both its sealed
timeline manifest and its usable native checkpoint. A later continuation leaves
the selected boundary intact. The first native attempt and later retries use the
saved checkpoint.

The history store pins the newest visible turn for `/fork`. If that turn is
running, the child waits for the finish, sealed timeline manifest, and usable
provider checkpoint. Forge commits the source turn before native preparation.
The child transcript and picker preview begin with a “Forked from …” marker
that reads the parent's current name, followed by inherited rows from the
manifest and the child's own saved history. When a pending boundary becomes
available, Forge adds the inherited rows to the open document and keeps its
registered views active.

An open provider connection can have no turns to inherit. If the source neither ran nor inherited a turn, the child starts `ready` and opens a fresh binding without requesting a native fork. Otherwise the child opens its binding only after the native fork succeeds and its history ID is saved. A checkpoint that cannot be used for the native fork produces a boundary failure.

The native fork runs after preparation returns the writer, so a source can still start a turn between a `Current` decision and the provider's copy. The fork task then retries once against the checkpoint recorded in the child's fork point, which names the same history the child inherited. A fork that still fails leaves the child `failed`, and that state is not terminal: `SessionControllerRegistry::await_provider_fork` starts a new native attempt, under a new operation identity, for the next provider-bound request that finds the child `failed`, and concurrent requests share that attempt through the fork gate. A request that waited on an attempt reports that attempt's failure and leaves the retry to the next request.

A native fork of an idle source whose binding is not open yet opens that binding only as a fork source, and no owner reads its event stream until the source runs a turn. `ProviderBridge::retire_owner` drops a stream that no owner took before it waits for the stream's published events to be consumed; otherwise closing that session, and every close queued behind it, would wait forever.

Reconnect responses carry admitted events and a state snapshot with independent lifetimes. `forge.client` replays a retained publication page before invoking its response consumer, so rejecting an invalidated snapshot cannot discard an acknowledged retraction, approval, or command completion. `HarnessSnapshot.receive_publication` retains the page receipt even when the controller rejects the state snapshot; only the matching owner confirmation advances the reconnect cursor. Live and replayed copies share the transport's publication deduplication. A cursorless attachment accepts the host's admitted-prefix anchor only when the matching page confirmation arrives; later pages must extend its confirmed cursor.

### Aside sessions

`/btw <question>` answers a question about a session without interrupting it. It sends `session.fork` with `aside: true`. Admission records an Aside whose immediate history source is its origin. An ordinary fork of an Aside projects the same origin, and an Aside opened from another Aside uses its immediate source. On reopen the host resolves the origin's current name. `ProviderRequest::standing_sections` adds an `<aside>` section that names the origin and states the aside's role. The provider gets it once per binding and again after compaction. `session_tools_enabled` keeps the `harness_session_*` tools on regardless of `/config`, because inspecting the origin is the aside's purpose. `harness_session_exchange` reports an unfinished exchange's commentary so the aside can read a turn that is still running. The registry offers `origin_message`, the aside's only write to its origin.

`origin_message` delivers through `SessionMessageRouter`, which `BrokerRuntime` owns and `SessionControllerRegistry` binds, because a broker owns one session and cannot reach another session's controller. `SessionControllerRegistry::deliver_session_message` resolves the origin, waits for its own fork, attaches its publishers to the editor connection retained from the latest request, and submits the message as a `TurnKind::SessionMessage` that names the sending aside. The queue shows the turn's label, and the origin's model receives a `<session_message>` data element whose fixed instructions let it act on the message only where it agrees with the origin user's requests, so an aside's words never arrive with the origin user's authority. `CommandRequest::from_host_input` attaches the typed turn after the editor's own decoding, because `CommandRequest::from_input` never accepts one from an editor request. `queue` delivery, the default, waits behind the origin's running turn and queued input and never resumes a queue the user suspended; `steer` delivery carries the queue's control revision and enters the running turn as the user's own steering would. The registry releases the retained connection once shutdown has quiesced every request, so the outbound channel still closes with the editor.

## Commands and operations

`session.provider.usage.get` reads quota and native session consumption
outside the exchange owner's command queue. The service releases request
admission before waiting for the provider. The bridge pins the exact binding
through the read and checks its identity before returning the observation.
The service also checks the provider generation when the reply arrives.
Quota data stays in memory. The editor scopes replies to the requesting view
and can redraw reset countdowns without issuing another usage request.
The Usage picker requests this reading when it opens Overview and uses the
same reading for the native meter on By session.

`session.usage.tokens.get` reads retained token expenditure separately from
provider quota, so either reading can succeed while the other is unavailable.
The host reads one committed history snapshot off the prompt queue. It
reconciles each exchange's reports through the canonical usage ledger without
loading transcript content. Each turn belongs to its original session, even
when its history is visible through a fork. Managed child sessions carry the
same root ID at every depth, so the query counts their follow-ups and nested
work without replaying or traversing delegation reports. Input and output
subtotals carry independent missing-measurement flags.

`session.usage.breakdown.get` reads the same ledger for one usage tab.
The picker requests token totals and Copilot's `overview` breakdown on the
first visit to By session. Other breakdowns load when their tabs first open.
It groups by confirmed turn model or the managed session's saved profile.
The cache hit rate pairs input and cache reads on the same calls. Billing
reads run after releasing the history snapshot and never open child
conversations. An unavailable provider read leaves retained tokens visible.

With indexed history, the session owner retains command order and progress in memory. The owner publishes progress for input or task mutations after their domain transaction commits. Provider and command diagnostics go to tracing. Recovery uses the prompt, task, and execution records committed by the relevant handler.

The exchange opening retains the session-local ordinal used by task and turn addresses. History readers use the opening event ID for ordering and fork cutoffs. Hydration restores the ordinal assigned at admission so task authorities still address the same turn after reopening.

When the owner retracts an exchange, it settles any outstanding native request and records the retraction in the same transaction as closure. The event leaves prompt references and late native receipt addresses intact. History, fork selection, and native resume selection skip the exchange when they can see the retraction. An earlier fork cutoff still sees the original opening.

A mutation that times out leaves the client unsure whether it ran, so retrying it blindly can apply it twice. `forge.command` prevents this by giving each mutation an immutable identity bound to the session, host epoch, method, and arguments. Rust records the response before delivering it, so a duplicate request returns the recorded response, and a client that lost an acknowledgement can ask `session.command.status.get`.

`session.command.apply` persists an operation ID before dispatch, and a compare-and-set claim lets each intent run once. `session.command.operation.get` can report an uncertain outcome but never replays it, and a restarted host never authorizes replay. A request rejected locally carries `not_admitted`, so the UI never reports an unknown outcome for a request that never left Neovim.

The live owner retains immutable request identities, FIFO order, and command progress. It uses that state to attach a duplicate waiter or return a completed result. The history writer commits command evidence before the owner exposes a new revision. Task and input transactions stage their command revision alongside domain changes and publish it after the commit succeeds. A replacement owner starts with an empty command queue. Its committed tasks, authored prompts, admitted turns, settings, and child operations supply the state the editor can recover.

The exchange driver and standalone provider operations hand prepared
lifecycle evidence to the history writer by value. The writer borrows the
record inside its transaction, and any dependent publication still waits
for the commit result.

For commands handled by the transport coordinator, the first response from the matching attempt shares its immutable outcome with the receipt. A repeated request gets a response with its own request ID and the same outcome. Status reads serialize the receipt with the original response ID.

Settings, permission, model, resource, compaction, and cancellation commands
enter the exchange owner's FIFO in admission order. A transition collects
conflicting execution, applies the latest intent, and resumes the same exchange
when its task remains active. The resumed turn receives the exact typed input
from the live request captured before collection. A history-selected continuation
reads the retained input of its selected turn. The request preserves plan
revision context, check results, notices, and selected attachments. A later pause
prevents an earlier change from restarting work.

Permission toggles compose with the preceding pending selection. Approval-mode
changes apply directly to bound callbacks and their pending mode-governed
requests. Proposal reviews and their own decisions keep their workflow authority.
An interrupted configuration attempt contributes no task progress. The resumed
attempt can contribute progress on normal completion, and the exchange spends
its allowance once at close.

`Admission::evaluate` reads an `AdmissionFacts` snapshot to decide which
commands, turns, tools, deliveries, and transitions can start. Execution
commands wait while collection or provider restart owns the binding, or while
native observation is unavailable. Model and effort changes wait until the
provider starts the dispatched turn. The editor marks the waiting change with
`*` and the owner applies it when it can collect and replace the turn under
the new settings.

Explicit Stop and queue-only commands can pass that wait. A submit can enter
the queue immediately and steer when native execution is ready. Queue edits,
removals, and resumes update only the live owner. Retry authorizes a new send
attempt from the selected draft and waits for execution admission. An owner
whose provider observation failed reports that failure to dependent commands.

`forge.replica` keeps confirmed state, optimistic intents, and editor drafts apart. A reply removes only its matching intent and rebuilds the view over the newest confirmed state. Snapshots are scoped to their conversation, host generation, runtime epoch, and revision, so an older snapshot cannot replace newer state. A revision gap keeps the previous view until replacement state arrives. Failed state reads stay visible and retry after one, two, and four seconds (`controller.state_sync_retry_delays_ms`); a later successful read clears the failure and resets the sequence. A view keeps one `session.state.get` in flight per session and host generation, so an in-place session switch issues its own read, and a reply for a session the view no longer shows triggers a read of the current one. A `document_changed` patch does not discard an in-flight read, because the read's `timeline_revision` already orders it against the patch; a patch stamped with another runtime epoch or host generation is ignored.

A validated write-only change keeps the native binding. The owner commits an idle change directly. During generation it waits for admitted tool work before collecting the root turn, and a parent that still depends on running children can finish naturally. The owner publishes the committed policy before resuming the retained exchange with its captured input. The write-scope transition and Ctrl-I both wait for the old provider turn to settle. Independent check workers keep running through the replacement. Explicit Stop can supersede replay. If the replacement fails before accepting input, the command reports that the write scope changed and the interrupted turn failed to resume.

An indexed restart pause retains the interrupted turn and its settled items while leaving the exchange open. The same transaction pauses elapsed timing and ends the collected invocation's waits. Already committed approval decisions remain available when the exchange reopens.

## Tool execution deadlines

`ToolWatchdog` consumes typed item lifecycle observations from the ordered native stream and captures
each invocation's deadline once. The root broker and `AgentRuntime` stop provider
execution when the earliest unfinished tool expires and retain the timeout as a
failure. Output, title changes, and replayed start events cannot extend a deadline.
The root broker's `handle_foreground_timeout` also appends a `ToolTimeoutRecord` (item, title,
configured duration) to `Exchange::tool_timeout`. Providers report a call their interrupt stopped
only as interrupted, so the record is what marks that tool row failed with
`Failed: timed out after 10m; execution stopped.` and what keeps one
``Stopped: `title` exceeded its 10m tool timeout.`` row beside the exchange's turn errors after the
exchange's single failure notice is gone; the broker publishes no separate timeout diagnostic. The
exchange still fails, and no continuation turn follows. The watchdog names the call by the title
from the item's start, even when an approval or execution report armed the deadline first under
the item identifier.

A pending approval suspends its tool's deadline. Codex announces a command as running before it
asks to run it, so the deadline starts before the approval opens; with both timeouts at their
ten-minute defaults the tool deadline always fired first, interrupted the turn, cancelled the
approval as `TurnInterrupted`, and failed the exchange. The watchdog now observes
`PermissionApproval` events scoped to `ApprovalScope::Item`. A request moves the matching
invocation's deadline to `AwaitingApproval` with its remaining time, and the deadline restarts
from that remainder once every approval for the item resolves or is cancelled. An approval for an
item the watchdog has not yet admitted holds a full-duration entry, so the later start cannot arm
a deadline beneath the wait. Approvals without a tool subject leave every running deadline in
force. The approval's own timeout therefore decides the wait. Its rejection continues the work
through a permission-timeout turn only when the turn that asked was interrupted or failed, or had
already settled when the approval expired; see [permissions.md](permissions.md).

The approval-timeout watcher in `SessionController::attach_timeout` follows the current
invocation's `TurnCancellationSignal`. `TurnCancellation::arm` installs a fresh signal for every
turn and closes the previous one, so a closed signal means a new turn began, not that the session
ended: the watcher resubscribes to the current signal. Exiting on that closure would end the
watcher at the session's first turn and silently drop every later permission-timeout continuation.

While a foreground attempt runs, `ForegroundWait` holds a `ForegroundToolOwner` on its
watchdog, and the foreground is the sole collector of a timed-out turn. The inbox tool
monitor only signals expiry and waits for that owner to release before it collects
background work; two collectors racing for one native turn previously let either win, so
the exchange settled nondeterministically as failed or stranded in finalization. Foreground
timeout cleanup stops only the timed-out exchange through `cancel_exchange`, as owner
cancellation does, instead of closing the engine. Closing the engine dropped the interrupted
turn's terminal event and recorded the turn as a disconnected failure rather than
`Interrupted`. Because scoped collection leaves the stopped invocation registered with its
execution owner, failure settlement commits that invocation's settlement ticket after every
failure checkpoint and publication drains; an uncommitted ticket would reject the next prompt
with "execution owner is unavailable or already active". A cleanly collected timeout then finishes as a
settled `tool_timeout` response, as collected cancellation finishes as `turn_cancelled`.
A deadline found elapsed only after a cancel or restart already began collecting the turn
does not convert it into a timeout: the collected outcome settles the exchange, so a cancelled
prompt is still restored, and the foreground claims the timeout report so the inbox monitor
cannot later publish it against the settled invocation.

`SessionObservationInbox` routes tool observations to watchdogs by owner and exchange, not by
invocation. A steering message, child result, or check repair continues the exchange under a
successor invocation, and its events reach the inbox before the foreground adopts that scope;
a registry keyed by invocation never delivered them, so a hung tool in any continuation had no
deadline. Registering a new foreground's watchdog retires the previous one, which keeps its
admitted background deadlines and then lets its monitor end instead of parking for the
session's lifetime.

A steer is accepted under the invocation it was dispatched to. The parent's input receiver,
`ActiveSteering`, binds its event sink to the exchange's first invocation for the exchange's
whole life, so a steer into a successor invocation, such as the continuation that reports the
parent's children, once published its acceptance under the first invocation. The execution
owner and `HarnessBroker::apply_foreground_observation` both refuse an acceptance outside its
dispatched invocation ("acceptance receipt crosses foreground invocation"), so the exchange
failed, the parent's report stopped, and the steered prompt was lost on every provider.
`SteerCommand::deliver_to` rebinds the command's sink to the dispatched scope before the
`UserSteering` job steers it, so the acknowledged input waits for its consumption report on the
invocation whose turn will report it. A steer the provider refused is resent by
`SteerCommand::complete_with` as the prompt of a new invocation that only the execution owner
names, and its receipt still travels under the first invocation's sink, so the foreground
accepts an acceptance from any invocation the owner admitted for its own exchange; such a prompt
is recorded consumed on acceptance and needs no report.

A failure that leaves provider state unknown restarts the provider instead of stranding the
session. A turn that fails, a stop that cannot prove the provider idle, a collection task that
ends without its result, and an observation stream that closes each make the owner request a
restart on its own (`ExchangeDriver::restart_after_failure` and `restart_advance`), without
waiting for the next prompt. The owner holds every command and turn until the restart finishes.
Every stage of `ObservationRecovery` has a timed exit: a restart waits at most
`REQUEST_DEADLINE` for the stopped work it follows and `RESTART_DEADLINE` for collection,
replacement, and initialization together. A restart that reaches either deadline fails with
`ProviderLifecycleFailure::RestartOverdue`, which names the stage, and the session becomes
unavailable with that cause instead of holding later prompts. When the previous owner cannot
retire during replacement, for example over an open whose result stays uncertain, the restart
terminates that owner and installs a fresh observer, so leftovers of the old generation do not
fail the new one. A queue submission, retry, or resume that arrives during a restart is written
to the queue at once and answered. `SessionController::recover_session_events_for_queued_input`
requests the restart without awaiting it, and the input worker delivers the entry when the
owner is ready.
The failed turn stays retained in `failed_work` until the restart replaces it, and the restart
starts only once no input delivery is active, so the failed turn must not hold any delivery.
`HarnessBroker::fail_foreground` therefore retires the turn's steering lane as soon as the
failure is classified, and `finish_foreground_failure` releases any steering still buffered in
it. Steering whose preparation finishes after the failure finds the lane closed, and a buffered
command is dropped unread; either way its delivery observes the retired lane with a `Prepared`
submission and returns the message to the queue. Only a command the native turn never read is
released this way, and the adapter records `Sending` before it dispatches one, so a message the
provider received is reconciled instead and never sent again. The session's observation
listener (`attach_provider_events`) ends once a restart replaces its inbox: a failed
generation's inbox reports its failure as pending for good, and the owner drains only the
replacement, so serving the old inbox after a failed initialization woke the owner without end.
The listener also stays off the inbox while a foreground consumes it. A foreground drains the
inbox into its own queue and applies one event per publication acknowledgment, so a listener
draining beside it once applied a native child's later events while the foreground still held
the earlier ones, and the child's record refused each earlier event as a sequence regression.
`ForegroundTransaction::inbox_claim` holds a `SessionInboxClaim` for the transaction's life:
`has_unclaimed_pending` and `unclaimed_notified` keep the listener waiting, and
`drain_session_events` drains nothing, until the claim drops and wakes the listener for any
remainder. A foreground whose inbox closed or failed releases its claim early.
Success reopens execution, lifts the collection fence, and traces `exchange.restart.finished`. Failure closes execution for the
session's lifetime and publishes a `provider_restart_failed` error. Its text becomes the owner's
failure reason, so every command queued behind the restart and every later one fails at once:
`Admission::evaluate` starts commands of a failed owner even while its observation stream is
closed, and `command_start` rejects each one, cancellation with `provider_failed` and every
other command with `session_unavailable` carrying that reason. A new prompt's observation
recovery (`OwnerEvent::RecoverObservation`) in a failed owner answers with the same cause
instead of requesting another restart. A failed owner with no remaining work reports its turn
status as idle, so session shutdown still finishes; its observation listener then reports the
stream failure that no restart replaced. A failed owner never executes again, so `session.resume`
reopens it (`SessionControllerRegistry::resolve_reopening`): when the resolved controller's
activity is `Unavailable`, `SessionController::stop_failed_owner` collects its owner and tasks,
retires its binding with `SessionExecutionRegistry::forget`, and releases its lease, and the
registry evicts it and resolves a fresh controller from storage. `forget` also removes the
owner's registry slot, because retirement leaves the slot's closed observer in place and a fresh
controller would adopt it. The transcript and the saved queue survive, and the loaded queue
starts suspended as after a host restart. A queue resume, retry, or new submission recovers a
closed or uncertain provider generation before delivery, as a prompt does, so a resumed queue in
a session loaded with an uncertain configuration does not wait for a later submission. A resume
of a healthy owner returns it unchanged.
The replacement owner starts with no transcript document: `stop_failed_owner` closes the failed
owner's presentation, and the fresh controller's `SessionPresentation` answers every request for
that document with "session presentation is not open". The host does not restart, so the only
sign the editor gets is the resumed snapshot's new `runtime_epoch`, which
`HarnessBroker` draws once per owner. A Lua presentation therefore belongs to its session, its
host generation, and the runtime epoch its view held when it opened (`owner.runtime_epoch` in
`presentation.lua`). `host_owner_current` treats a differing epoch as it treats a new host
generation: the presentation stops reading and refuses the composer's prompt, and its close sends
nothing to the owner that never held the document. `session_navigation.activate` rebuilds a view
whose presentation names another epoch than the activated snapshot behind its panes, as it does
for a view returning on a new host, and `render` in `controller.lua` replaces such a presentation
when a state read is what reports the new epoch. A view that compared only the session and the
host generation kept the failed owner's presentation after a reopen: its transcript reads were
retried once a second without end, and the composer accepted prompts whose exchanges ran in the
host without ever being drawn.
The reopen rebuilds only this session's binding. A failure in the shared provider runtime can
affect other sessions that use it. A failed owner
never executes again, so the reopen skips its shutdown domain commit: `stop_failed_owner`
aborts the exchange task, which drops the broker lock and the owner's retained resources,
and storage keeps what was last committed. It then retries the binding's retirement twice,
each attempt bounded by `FAILED_OWNER_STOP_BOUND` (10 s, the shortest cleanup boundary the
provider API defines), and when neither succeeds it calls `Provider::thread_terminate`, which
ends the binding's native process or connection without awaiting settlement. Only a binding
that can be neither retired nor terminated fails the reopen, because releasing it would let
two live writers share one native conversation. A lease the old broker cannot release is
taken over by the replacement, which runs under the same client, once the old broker drops
its runtime lock.

The runtime lock records the attached client's identity in memory. Session saves,
metadata writers, and releases require that live authority. A release from a
different client leaves the owner's lock held.

Internal collection can retain a worker after its response deadline. It keeps
the exact owner, child quiescence, permits, and cleanup results until settlement.
Its backstop can force a binding whose native collection could not finish.
An internal transition that fails releases its host-settlement fence and records
the error. Its unfinished finalization is available to the next admission.

Explicit Stop commits the exchange outcome, pauses an active task and its
input, and acknowledges the command in the exchange owner. The provider and
check owners collect resources after the exchange outcome has committed.
Execution admission stays fenced while the retired provider binding still
owns native work. The owner retires check result inputs and tool receipts while
keeping the check histories. The same commit records any eligible provisional
opening retraction. The live queue receives a returned draft only after the
writer commits that retraction.

Stop can also revoke task creation or resume before it commits, including when
the task is still waiting for compatibility control. A task that already
committed keeps its receipt and any parked phase. A retained exchange whose
native send might have reached its provider without recording a checkpoint
cannot serve as a conversation rollback boundary. Earlier checkpoints remain
available when the rollback also removes that exchange.

Each Stop request has a command identity and a durable receipt. An exact retry
observes that receipt. A distinct request keeps its own queue position and
target. A follow-up submitted during Stop uses the Stop command identity as
its `after_control` value.

`ForegroundJob::disposition` distinguishes settlement work, reserved work that needs retirement, and new invocation work. Discarded jobs return a completion signal to their reducer. Late clarification, check-repair, stale-continuation, and compaction publications advance cancellation instead of reopening native execution or leaving a phase waiting for a discarded job.

The exchange and task records supply cancellation status. Reconnection reads those records and can query exact command status while the admitting owner remains live.

`CollectionStarted` pauses the exchange clock for internal transitions. Reconfiguration retains its existing cleanup status. Explicit Stop ends the exchange clock when its outcome commits. The Lua controller keeps one Stop request in flight per runtime epoch and ignores stale replies. Input retirement sees an idle foreground once its work ends even while execution admission remains fenced; otherwise input retirement and provider recovery would wait on each other.

The `tool_timeout` setting defaults to ten minutes and applies to shell commands as
well as tool calls. `SessionEventInbox` retains watchdogs for confirmed background
commands after foreground completion and routes their later terminal events to the
original watchdog. `CheckSupervisor` applies the same setting to each subprocess,
collects the terminated process tree, and stops the run on timeout. The `/config`
timeout endpoint saves this policy without interrupting the current provider turn.

## Durable storage

Version 109 stores history in `state/v109/state.sqlite3`. The writer commits each exchange and turn under its durable ID, and writes the saved display facts in the same transaction as the corresponding lifecycle or activity observation. At exchange close it commits the collapsed summary. For a forkable turn it seals the timeline manifest with the turn's final display writes. Retention follows each surviving manifest through its display versions, stream ranges, and artifacts. [Saved timeline hydration](timeline.md#saved-timeline-hydration)

The `session_event` ledger supplies operational evidence for recovery, delivery, and native checkpoint workflows. The saved display reader resolves local and inherited rows and their targets directly from persisted display facts and referenced content. A historical action that subsequently changes execution or history validates its authority through the owning workflow.

Each session records its creation type. Conversation and Background start independently. Fork, Aside, and Plan-view threads use their immediate parent as the history source, with a separate `fork` row that retains the selected source turn through native preparation and Ready. Aside origin resolution follows ordinary fork links to the first Aside, then reads its parent's current name. A Plan-view thread clears aside context. Background context follows inherited history across those links.

A Subagent uses its immediate parent as its spawning session and opens its own timeline. Following only Subagent parent links finds the coordinating root, which can itself be a Fork or Aside. Retention keeps structural ancestors needed by surviving descendants.

Harness separates persistent settings from disposable execution state beneath `stdpath("data")/forge/harness/`. `storage::state::VERSION` selects `state/vN/` for history, captured objects, plans, checkpoints, traces, check artifacts, and private provider runtimes. A bump requires explicit user approval because the new host starts with fresh state and cannot open older sessions or plans. During pre-alpha, prefer a bump over a migration for a fundamental change to storage or recovery. Ignore retired preferences and display markers while retaining the surrounding work.

The session encoder borrows the active session inside its versioned envelope.
Reads validate the format before decoding the owned session and checking its
task artifacts.

Recovery selects locally owned unfinished exchanges. An explicit historical
continuation reads the admitted input from its selected turn. The session
compaction status uses the latest root compaction opening and that operation's
newest revision. An update to an earlier compaction leaves the latest operation
as the status owner.

The session owner holds the live user queue. A replacement owner closes
unfinished exchanges and pauses active workflow tasks. It moves unconfirmed
deliveries into the required `session_recovery` table and retires their original
delivery records. The next new exchange records the packet with its first
provider turn and carries it in `<session_recovered>`. A confirmed start clears
the claim. Closing an exchange before confirmation releases it. Live check
delivery remains tied to the exchange that requested the check.
[Check collection and delivery](project-checks.md#exchange-completion)

Usage reports have their own rows keyed by exchange and accounting position.
Streaming updates validate the exact provider turn and the prior report before
appending or amending one row. History reads restore the report order and
derive turn totals from the same ledger. Structural commits synchronize these
rows in the transaction that commits the owning turns.
Late reports resolve the original settled turn. A retained timeline prepares
the accounting edit from that turn's ledger. The writer matches the durable
ledger fingerprint, turn frontier, and original report before committing the
receipt. If the retained inputs differ, the writer restores the accounting
from the normalized records. The next root opening seeds its baseline from
the preceding exchange's accounting directly.
Native completion checks the ordered writer prefix and the durable owner
before continuing. Provider observations commit their own changes before
that point.

The history schema stores ordered turn headers separately from the exchange
header and keeps a per-exchange accounting fingerprint in the normalized
ledger. Addressed and structural writes commit that fingerprint with its
reports and native completion durations. An ordinary native start appends its address and header
against the retained turn predecessor. That transaction clears the prior
turn's cancellation and unrecorded-work flags when they are set. The broker
checks a historical start replay against the original turn header without
loading the exchange. A matching start timestamp has no effect and a changed
timestamp fails. An unknown address continues through turn admission. Starts
that also change the exchange phase or carry adopted history use the
structural save. The native address resolves a single turn for a model
confirmation or diagnostic. That edit and its elapsed coordinate commit
together after the writer prefix. History reads validate the header's order
and owner before attaching its items, messages, and accounting.
Native completion retains its accounting position separately from the turn
header. A prepared completion identifies the admitted message and tool
lifecycles, amended reports, and released tool occupancy. For an ordinary
root or retained managed turn, the writer commits those records together
before the live exchange and timeline apply the receipt.
A first native completion received after provisional settlement resolves the
original turn even if its timeline owner is unavailable. The transaction
prepares completion from the normalized header, accounting ledger, and
affected tool owners, then commits the same addressed lifecycle records.
If the retained projection cannot apply the receipt, presentation reloads
metadata for the original exchange and retains deferred tool output. Missing
topology triggers session reconciliation.

Checkpoint entry and settlement use addressed writes when the durable native
terminal receipt and active tool owners match. They retain running background
work and close its foreground occupancy at the recorded boundary. The
initial checkpoint commits its baseline with the check owner. Collection
acknowledgements change only the retained collection value in the stored
clock. Finalization revalidation reads the latest root turn boundary and
delegated attribution opens only the child named by its source reference.

Foreground answer waits commit their question membership and occupied clock
interval together. A rejected write restores the exchange's live wait state
before any timeline publication.

An ordinary resume updates the open exchange clock, admission fields, and
the selected steering attachments in one transaction. The writer checks their durable
predecessors and leaves turn and source order records in place.

`settings.db` owns global and workspace choices, provider tuning and selection, model pins, resource selections, logging preferences, and receipts that prevent replay of persistent mutations. Session overrides and settings-application snapshots live in the versioned history database. The settings store validates its exact schema. An unsupported record or corrupt canonical schema reports its cause.

Startup validates `layout.json` before opening providers or storage owners. A positively recognized retired layout stops startup with an error requiring `:ForgeHistoryClear`. Under the layout gate, the command checks old leases, database owners, and repository process evidence before moving or deleting files. It keeps a compatible `settings.db` and permission rules at their existing paths. It moves incompatible settings databases and their SQLite sidecars, old provider selection, logging files, and legacy JSON subagent profiles to `retired-settings/` for manual recovery. Archive conflicts stop cleanup before any setting file moves. The interrupted-reset record lives outside the root and persists until cleanup publishes the canonical layout. Missing markers alone do not authorize deletion. Root aliases remain invalid, and cleanup removes generated junctions without entering their targets.

The reset leaves `reset-notice.txt` at the root because the editor that ran the command has stopped its host and discards the command's standard error on success. `storage::layout::take_reset_notice` removes the notice under the layout gate, and `HarnessService::initialize` returns its text as `storage_notice` after registering the next Harness session. Services-only initialization leaves the notice pending. A host that stops between reading and removing the file leaves it for the next start, and a failed take is logged without failing startup.

`storage::state` owns ordinary version cleanup. State users retain `locks/vN.lock` through their final dependent operation; cleanup also checks retired `state-locks/vN.lock` files. `:ForgeHistoryClear` collects its editor's host and attempts every version, preserving an entire version whenever ownership or repository process collection remains unresolved. It preserves canonical settings and shared repository lock files, reports individual failures, and can remove stale versions while another version remains live. Filesystem deletion failures can leave a partial version and remain visible.

History uses SQLite WAL mode with FULL synchronization. A configuration
transaction captures its preference update with the session's recovery intent.
Completion applies that preference in the persistent store and acknowledges the
intent. A persistent receipt makes that preference update idempotent if the
process exits between the commits. Mutating transactions take write admission
before reading baselines, while history readers retain snapshots without
blocking commits.

The input queue belongs to the live session owner. Authored prompts, admitted
turn inputs, and workflow delivery evidence commit through their own history
writers. Changes to unsent edits, ordering, and configured overrides stay with
the live queue.

The editor applies contiguous input revisions as addressed upserts and
removals. Claims publish the new delivery state in that same revision. A
middle insertion or a Stop reordering carries the ordered snapshot, and a
revision gap triggers a fresh snapshot read. Operation replay returns the
retained outcome with the current snapshot. Admission lookups keep the original
outcome and revision.

A replacement turn carries only the selected outstanding steer inputs.
The owner captures their typed content and attachments before collection
releases the request. The new admission names the selected input IDs and
their owner, so the writer can preserve their source order and the live queue
can remove the matching rows. The provider's consumption evidence places
each observed steer once.

Task-start acceptance releases the original exchange's child wait in the same
transaction that records the task-start event. Review-only acceptance releases
the wait without adding a timeline row. A repeated receipt keeps the first
event's owner, source boundary, and timestamp.

Message records own their native item IDs, metadata, and ordered UTF-8 chunks.
The exchange commits message admission and its turn address together with the
history metadata. A live prose append writes one chunk and its stream summary.
Classification and completion of an existing prose or reasoning
item commit against its durable state, byte count, and append sequence. They
wait for queued appends and preserve the chunks unless the provider supplies
different final text. History reads reconstruct the display entries from the
stored item role and visibility. The turn addresses streamed messages by
provider item identity and keeps no current-message cursor.
Native echoes commit their message, changed steering rows, and source splice
in one transaction. A replacement submission can consume several retained
rows without moving them. An early echo after a final response commits its
exact follow-up marker in the same transaction. Acknowledgement commits the
input and advances elapsed time before applying the change to the live record.
The source edit can append to the tail, insert before dispatched output, or replace an early
echo's source link while preserving the native item and retiring its marker
in the same transaction. The exchange takes ownership of a new prepared input
when it installs the row. A repeated acknowledgement addresses its original
retained row. Publication copies the input only when its consumed form belongs
in the notification. An active child wait releases its exact header
membership and occupancy in the input transaction, preserving other blockers.
Readers reconstruct message bodies within the same SQLite snapshot as their
exchange metadata. The indexed provider address
includes the session, agent, invocation, and turn, so resolving an earlier
event does not search embedded turn JSON.

The history store keeps native item order separately from the
exchange header and links each durable source node by identity. Tool
admission records the commentary owner and group position chosen at that
time. An ordinary message or tool start commits its turn item, source
predecessor, and stream in one transaction. History reads reconstruct the
source order before joining message bodies and tool metadata. Derived
timeline rows use the resulting source order. An addressed source edit
advances a revision that prepared rollback checks alongside the header.
Child admission appends the parent delegation to that source chain and
creates the child exchange and task in the same transaction.
Instruction and skill reads validate the original durable turn and resume the
committed source chain at the recorded predecessor. Once earlier stream writes
settle, one transaction appends the read rows and advances the exchange's
elapsed coordinate.

A host file effect updates its callback record at the verified position in
the exchange header. Appending checks the retained predecessor. A later
native tool correlation fills the same callback's vacant item identity. The
broker acknowledges the effect and releases its mutation reservation after the
transaction commits. Completion-time effects also retain the staged provider
checkpoint and paused clock without refreshing native history.

Native checklist evidence commits against the original running turn and
the prior checklist revision. A tool's first attribution commits the
checklist and tool owner with the corresponding admission, metadata,
or output write. The live owner publishes the checklist after persistence.
Historical checklist evidence resolves the same turn address and updates
its original entry while preserving the current session status.
Tool descriptor, title, argument, and file-change evidence writes the
original tool and its elapsed coordinate. Streamed arguments append at the
committed byte offset. Argument-only changes update the retained native
record without publishing a transcript revision.

An admitted exchange compaction keeps its evidence in its original source
row. Native updates resolve the row by thread and compaction identity
within the session, preferring the named exchange when the event carries
an invocation. Coalescing evidence updates the payload and source revision
in one transaction. The first late observation that names an admitted
turn appends at that exchange's durable source tail. The transaction
links the new row and advances the tail without hydrating exchange
history. Session compactions have an index over provider identity that
preserves their admitted timeline row IDs. Detached recovery marks running
exchange compactions unconfirmed at or after their observed start, preserving
their source positions.

While the foreground root runs, a compaction update owned by a finished
exchange publishes its committed row through the retained timeline owner.
The publication preserves the current session status. First admissions and
incompatible projections use timeline reconciliation to establish their
source position or status.

The history header holds the order of commentary tools. The tool table owns
their projections, native execution evidence, and background lifetime
certificates. The history encoder borrows the header and these references.
After admission, a tool lifecycle transition can commit its tool row and the
exchange's occupancy clock in one transaction without encoding the header.
Tool rows record their occupancy membership. The clock row holds the exchange
clock, interval totals, and active counts. Readers join these records with
non-tool blockers and keep the newest elapsed coordinate from the tool clock
and message streams.
For a late append on the primary session, the indexed owner supplies the
committed byte count, character count, and SHA-256 checkpoint. The writer
revalidates the certificate and offset before committing new chunks and the
summary. A late completion uses the same address and the native completion
reducer. It waits for queued output before committing the final tool record
and closing its occupancy interval. An identical completion replay leaves
the original result in place. A contradictory completion returns an error.
Late descriptor, title, input, and change observations use the same addressed
tool record. They preserve its output and update its occupancy only while the
original background execution is still running.
An authoritative output replacement waits for queued appends, replaces only
the addressed tool's chunks and digest, and resets that tool's append cursor.
For a live root or managed child, the writer checks the accepted byte count and
digest of the previous output and commits the exchange's elapsed time with the
replacement. The original turn and tool still determine whether output is accepted.
The retained transcript clears the parsed output prefix and redraws the tool's
expanded body. File changes retain their structural projection so replacement can
refresh the rendered diff.
These records belong to disposable state version 95.

`HistoryWriter` (`storage/writer.rs`) owns one named thread per state root and commits on behalf of its callers, because a `FULL` commit waits on the disk and a caller that commits inline paces every task behind it by that disk. The thread drains its queue, runs each queued command in its own savepoint inside one transaction, and commits once, so a burst of writes shares one sync. An awaited command returns after its batch commits and receives its own error. A write-behind command returns a ticket at once. Streamed message, reasoning, and tool-output text is write-behind: the broker queues an addressed append for publication. A message append names its original provider item and local turn, byte offset, and append sequence. The writer rejects a gap or a conflicting replay and accepts an identical committed chunk. A crash or a shutdown that outruns its deadline therefore loses the queued tail of streamed text; the saved text stays a prefix of what was shown. A write-behind command that fails fences its session scope: the writer skips that scope's later commands, the next exchange save on the broker's handle returns `WriteBehindFailure`, and the driver's per-step check (`history_failure_apply`) marks owner storage unavailable. A lock timeout at `BEGIN` fails the awaited commands of that batch and leaves the write-behind commands queued for the next attempt; at 256 queued write-behind commands `enqueue` waits for the writer, so nothing is dropped. The broker's own connection (`OrderedConnection`) waits for the work it queued before its next direct statement, which keeps its reads and writes ordered after the queued saves. The broker keeps that connection by design. A WAL reader on its own connection never waits for another session's commit, and the broker's wait covers only the saves its own session queued. A broker that borrowed the writer's store for each read would queue every session's reads behind every other session's disk sync, and would move the per-session lock and exchange cache that its store holds onto a store shared by the whole root.

Every other history owner borrows the writer's store instead of opening a handle. `HistoryWriter::lease` hands the store to the calling thread in queue order and the writer thread waits until the lease returns, so the holder's statements are ordered after everything queued before it; the command journal, the question controller, and the publication outbox each take a lease per operation, and `HistoryWriter::lease_for` serves one-off writes. A lease stays on its thread and cannot cross an `await`, and a thread holds at most one, so code that runs another owner inside its own transaction (session deletion) keeps a connection of its own. `CommandJournal::append_core` uses `HistoryWriter::commit`, which joins the next batch and returns after that batch commits. `HistoryReader::current` (`storage/reader.rs`) waits for the write-behind queue and then lends a standing read-only handle from the root's pool, which closes with the last writer handle. Four direct opens remain, each marked with the reason at its `#[expect(clippy::disallowed_methods)]`: the broker's session-long store, Background preparation, session deletion, and history clearing.

The reducer step runs off the runtime workers. `ForegroundRuntime::apply_update`, `finish_foreground`, and the reconnect capture take the broker with `lock_owned` and run inside `spawn_blocking`, so the step's remaining synchronous commits and its projection work never hold a worker that the transport and other sessions queue behind. `off_worker` gives the same protection to a lease or an awaited commit taken on a multi-thread runtime worker.

Each live session owner holds an operating-system file lock for the controller's lifetime. The operating system releases the lock when the process exits, so recovery needs no heartbeat. Owner-checked saves stop a stale broker from overwriting its replacement. A lock collision returns structured lease metadata, and Neovim then offers Retry and Start New Session, plus Fork Session when the backend supports it. Deleting a session takes the lock and commits an intent before filesystem cleanup, and interrupted cleanup resumes at startup.

Sessions and preferences decode at the current format, defined by `SESSION_FORMAT_VERSION` and `PREFERENCE_FORMAT_VERSION` in `storage/mod.rs`. The version-directory boundary excludes incompatible history before domain decoding. Record-version checks reject malformed or mismatched session records in an otherwise current database. Tool output is stored as ordered `tool_output_chunk` rows keyed by exchange, turn, call, and byte offset. Streamed chunks are saved after they are shown: the writer appends each one only where it continues the saved byte offset, so saved output is always a prefix of shown output. Observer connections are read-only, so renames, exchange comments, declaration reads, and rollback previews work during a provider turn.

## Input delivery

The exchange owner reads pending task entry and continuation work directly from
the current task revision. It admits at most one successor after the current
exchange closes and revalidates that revision before dispatch. Pending direct
input and question work keep their priority, and a ready task step runs before
queued follow-ups. A paused or otherwise waiting task lets follow-ups advance.
The admitted turn records the typed task input under its owning revision.

Each turn can contribute progress to its owning task exchange. When that
exchange closes, the task evaluates the accumulated progress, charges its
continuation budget once, and records a successor if work remains. Replies to
checks can add turns to the same exchange, so the close transaction owns the
decision. Replaying that close leaves the task's recorded decision in place.

Once the required answers for an interrupted chat have reached the provider, the
question state can authorize one automatic continuation. The exchange owner
selects it at the exchange boundary and rebuilds its instruction from the
original question's exchange. The question owner retains the delivery
authority, so the continuation can run alongside queued composer drafts.

Editor prompts capture an absolute source path and the selected text or cursor
line before collecting the request. They pin an existing active session at
invocation. If a submission needs a session, commands confirmed while creation
is pending share its reply. The host creates the session in its workspace and
Lua binds that session to retained buffers without opening a tab. Both commands
enter the same automatic user input path as the composer, so the owner controls
steering, queuing, and transcript publication.

The global `A` launcher captures the editor excerpt before navigating to the
active session. It shares the timeline's draft append path, which adds a quote
after the existing composer text without submitting or changing attached paths. Buffer-local view mappings take precedence.

Harness `@` completion walks the directory Neovim started in once per Blink
completion context. The editor captures that directory before plugin setup,
so changing directories or switching Harness sessions does not retarget it.
The fzf walker needs terminal input, so a Nushell job runs it on a private PTY
and redirects its NUL-separated paths to a temporary file. The source reads the
snapshot on a worker and removes the file. A new query filters the snapshot
asynchronously with fzf. Extending a query can filter its previous full match
set instead. Only the current request publishes items, up to Blink's menu limit.
Blink retains insertion and label rendering but honors the source order.

Leading `../` segments switch completion to directory browsing. The source
ascends from the launch directory, then resolves any directory components
before the last slash. An asynchronous directory scan supplies only direct
children, so `@../` does not walk an entire parent tree. The source reuses the
snapshot while edits stay in the same directory and preserves the typed path
prefix in each completion.

The session owner holds the user queue in `SessionInputQueue`, and
`session.input.*` works without the provider execution lock. Ctrl-S submits
an automatic prompt, which steers a running turn when the provider admits
steering. Ctrl-Q queues a follow-up. Each group keeps FIFO order. A live
owner publishes queue state on reconnect. A new owner starts with an empty
queue and the composer can recall saved authored prompts.

Stop pauses the queue. An automatic submission resumes it only if its
`control_revision` or `after_control` names the pause that the user acted
after. The editor captures those values at the key press, before waiting for
pending paste or submitting the draft. When Neovim defers its interrupt
handler, `reserve_stop` records the operation ID at the key press so the
next submission can still address it. Resuming converts held automatic
prompts to ordinary follow-ups and lets the resuming prompt run first.

The active `SteeringLane` preserves handoff order while independent
acknowledgements can overlap. A worker holds its ordering permit through
attachment preparation and transport handoff. An adapter without a handoff
signal releases the permit when its steering call completes.

Ctrl-Q retains `/model` arguments as configuration on the queued entry, including
configuration-only entries with empty prompt text. Lua reconstructs the command
for queue display and editing. Rust applies the configuration only when that entry
is eligible for delivery and consumes an empty prompt without starting a turn.
Ctrl-S settings-only model commands use the immediate configuration coordinator.

Lua refuses edits of pending submissions: their immutable command is already in
flight, but their local display entry cannot yet acquire a host reservation. Once
acknowledged, edits follow the host reservation path. A commit that removes an entry blocks reopening that
entry until its result settles, even while the confirmed queue still displays it.
The block clears on success or failure. Delivery can still win before
a reservation is granted. Submitting or navigating an edit whose target has left
the queue releases editor ownership and preserves nonempty composer text as a
normal draft without resending it. Transport events update queue state immediately;
their presentation work is coalesced into one scheduled render per event-loop burst.

The owner applies queue mutations at their expected revisions. Lua reserves
a queued message for editing after its last published edit revision.
`queue_editor.finish` keeps the saved text visible until the host publishes
a newer queue revision. A rejected commit restores the current host copy.

Provider acceptance and queue acknowledgement have separate signals. A
positive no-send result can return an ordinary user steer to the live queue
as a follow-up. Its next admission opens a separate exchange. A send timeout,
disconnect, or native rejection leaves the draft available for explicit
Retry, edit, or removal while the owner is live. Retry creates a new send
attempt using the existing authored prompt ID. The durable authored prompt
and attachment paths remain available through recall if the session owner
exits. [Provider input delivery](../provider-submissions.md)

When the provider accepts a steering input that starts a task, indexed history
records the entry under the original exchange and local turn request. The
transaction checks the preceding source item and releases the child wait at
the same boundary. Replay keeps the original entry and leaves any newer wait
in place. A review-only entry records acceptance and releases the wait without
adding a transcript notice.

Lua owns the unsent draft, and typing sends nothing to Rust. Ctrl-S and Ctrl-Q
capture the draft and send one `session.input.apply` with the text and typed
attachments. `composer_draft.take` clears the captured draft for prompt submits
and for task commands such as `/plan` and `/goal`. A rejection restores it if
the composer is free. Otherwise Lua keeps it available for recovery alongside
the newer draft. `CommandIntake` records the command and hands it to the exchange
driver before sending `input_received`. Document sync reads those admitted
commands and the applied input snapshot independently of the exchange driver.
The driver applies queue control and resolves delivery in command order. Rust
publishes a durable running exchange before provider preparation. Editing a
queued prompt reserves its entry.

Steering selection and claim validation use the same ordering from the input
snapshot. They take eligible user steers in submission order, then question
feedback for the active invocation. A queued follow-up can be reserved for an
edit or waiting on a retry while those messages go out. The adapter's ordered
handoff still controls when the next native send can begin.

A pasted file path is an ordered composer selection separate from prompt text. Lua checks pasted sources asynchronously and shows their filenames outside the editable text. The host resolves relative selections against the session workspace, saves authored paths with the prompt, and captures the current selection with admitted input. Recall restores saved paths even when the source has moved or disappeared. The provider handoff validates and reads the current file.

The submit binding waits for preceding paste events before reading the draft. It leaves Insert mode when an ordinary prompt passes the composer checks, and only if the submitting composer is still focused. A blocked or stale submission does not change the editor mode.

### Steering consumption

A provider can acknowledge a steer before the next model request reads it.
`ExchangeInput::consumption` keeps acknowledged input awaiting the
provider's consumption report. The report carries the submission identity
and belongs to the original invocation. It can arrive before
acknowledgement, in which case the owner reuses its saved source position.
Repeating either observation leaves one row.

A consumed steer always belongs to its admitted turn and exchange. The
history writer saves its source position and updates its display record
with the observation. An accepted steer with no consumption report becomes
Unconfirmed when the invocation settles. A live editor reconnect retains
its owner's awaiting-consumption state. [Adapter consumption evidence](../provider-submissions.md#acceptance-and-consumption)

## Exchanges and cancellation

Admission owns the staged exchange until foreground setup succeeds. The
foreground driver then takes the exchange and its runtime together. Setup
errors leave both with admission so failure handling can settle the same
exchange.

Ctrl-C collects the stopped invocation before deciding whether to undo a
user-started opening exchange. Reasoning alone leaves it eligible. Assistant
prose or tool activity, including activity received during collection, keeps the
exchange in the transcript as cancelled. Early undo reuses the conversation
boundary and transcript update from `/undo`. This keeps the task paused and
resumes input admission after the provider settles the rewind.

An exchange indexes turns by their original invocation. Each turn indexes native
items and local message IDs. The exchange indexes source nodes, visible entry
anchors, and admitted tools by their original turn and commentary owner. A
message delta updates its text in place. A visibility or role change updates
the entry at its anchor, preserving any activity the entry owns. A new tool
validates its first event before the exchange admits its item and installs its
commentary link. Later tool events update that execution and adjust the counters
from its old and new state. Output alone changes neither the counters nor the
commentary owner.

The exchange indexes response candidates by source order. The newest
candidate is available as an answer once every required complete check
result precedes its source node. Check attachment resolves the original
admission boundary against the stored nodes and finds the commentary
owner at that position.

Accounting indexes reports by turn and report ID, and groups correlated
observations by model call. It stages the affected calls and validates the
cumulative intervals whose predecessor changed before committing any
measurements. Per-turn counters preserve unavailable categories and overflow.
An ordered index maintains the answer totals after the latest unmeasured
output, and the turn keeps its explicit duration total as reports arrive.
Loading the exchange rebuilds these indexes from its durable reports and
completions.

Ctrl-I targets the observed root invocation, not the next available exchange.
After collecting it, the native command continues the parked exchange named by
its scope. The history transaction adopts selected unsent steers and removes
their queue entries together. Already recorded, unread steers keep their rows.
One replacement request carries both groups in order. Uncertain delivery blocks
the handoff. Active child work prevents the interrupt, and Ctrl-C can supersede it.

The transfer validates the selected queue entries and prepares their new
exchange rows before retiring unused send attempts. It stages those rows and
queue removals in place. If the history transaction fails, it restores the
removed queue entries at their prior positions and removes only the staged
exchange rows and their index entries.

`ExchangeNode` preserves the order of turn content, delegations, clarifications, steering, plan resolution, and artifact changes. The shared session execution engine owns each admitted invocation and retains native submission and collection independently of foreground result waiters. The shared native runner retains terminal evidence and completes provider collection before the authoritative `Turn.Completed` event. Harness then applies its host commit ticket. An RPC acceptance, a message completion, or an interruption acknowledgement cannot replace that event. A native command can have a longer lifetime than the foreground invocation that started it.

The first provider compaction observation for a live exchange appends one source node against that exchange's current durable tail. Later observations edit the same node. The broker updates the live owner and publishes the row after the transaction commits. A validated terminal receipt includes running compactions on the same native thread in the completing exchange. When the provider cannot compact in the background, the terminal transaction records those compactions as unconfirmed alongside the turn, accounting, messages, and tools. A rejected receipt leaves every row intact. Providers that support background compaction continue to report the operation independently. Compactions owned by other exchanges or other threads keep their own lifecycle. Indexed history resolves a late first observation through its admitted native turn and appends it to that exchange's source. A subsequent observation revises the original compaction row while preserving the exchange and turn completion. After owner loss, recovery settles running compactions of unfinished exchanges in the same transaction as their detached turns. The compaction's completion time reflects its last retained observation.

The adapter marks a known running command with `ToolItemEvent::Backgrounded` before reporting normal foreground completion. `ToolStore` persists that lifetime on the original invocation and keeps the command running until its native completion arrives. Unmarked unfinished tools still settle as interrupted when the foreground turn ends. A turn ending in cancellation, interruption, or failure settles its running tools even when they were marked as background work, and a later completion cannot reopen a terminal result.

`thread_open` returns the binding's sole ordered observation stream atomically with its identity and effective capabilities. That stream also carries background-command output and provider-initiated compaction after foreground settlement. The binding registry resolves normalized thread, turn, and item identities to their original execution owner before forwarding them. The session collector queues events without waiting for the broker lock, so foreground work cannot block intake; the active broker drains invocation events before session events so lifetime admission precedes late completion. Delivery resolves the original stored tool and permits completion only while that exact background execution is still running. Output chunks are queued for the history writer when they are published, historical updates preserve the current foreground view, and a failed subscription is reported rather than treated as an empty stream.

Managed children consume that same session-event contract alongside their invocation stream. `AgentRuntime` consumes identity observations and open results from the same retained owner, continues forwarding during shutdown, and drains final events before reporting child completion. No active-session identity polling roundtrip runs alongside that owner. Every forwarded invocation must belong to the current child and task; a foreign observation fails the task without bypassing cleanup. This ordering prevents a stopped child command from remaining marked as running after its child has completed.

A correlated `Turn.Error` received after collection remains append-only diagnostic history on its original turn. Harness deduplicates that observation and persists it without reopening execution or replacing the immutable `CompletedTurn`, native outcome, or retry decision. A valid diagnostic alone does not fence a healthy binding.

A completed turn whose actual model remains unknown can accept its first positively correlated `ModelResolved` observation. That refinement belongs only to the original turn and survives reload; it does not confirm a successor's model or replace configured defaults. A completed turn with a known actual model rejects a conflicting late change.

The winbar displays `Session.resolved_model` when the provider has reported one and the configured model otherwise, because the user's selection is the model the provider runs. It names that model by its catalog label, and until the catalog loads it uses `Session.model_label`, the label recorded when the model was selected and kept in the provider preference's `ModelSetting.label`. An ACP catalog appears only after a binding opens, so without the saved label a new session would show the raw alias `opus` instead of "Opus 5.5". The label is presentation only: `HarnessSession::select_model` replaces it with every model change, and configuration with a catalog refreshes it because an alias can later name a newer model. A provider-reported model takes precedence only because it can name what an alias such as `default` selected, or a substitution the provider made. A started turn has no model evidence until its own `ModelResolved` arrives, so the broker keeps the previous resolved model when a turn starts and replaces it only with the new turn's resolved model; configuration that selects a different model clears it.

The winbar's thinking and speed values, and its waiting `*`, come from the editor, because the session snapshot carries only applied settings. `selected_settings` in `views/harness/controller.lua` layers the changes the host has not applied over the applied session: first each `session.configure` request in the order sent, then each unsettled queued input that carries `config`, which applies at its hand-off. A model change without a thinking level takes the model's catalog default, as `HarnessBroker::build_configuration_candidate` does. A request records whether it waits: one sent while a turn runs or hands off (`activity.turn_pending`) is answered only after the stopped turn restarts on the change, and every request sent after a waiting one waits behind it. A request sent while idle does not wait, although the host takes a second or two to answer it, because `SettingsRun` fetches the provider's model list to validate the change and the owner's activity reads `working` meanwhile; the winbar shows its value at once, so a second effort key press also steps from it. The marker shows while a waiting change or queued `config` is pending and a selected value differs from the applied one. A request leaves the list when the host answers, applied or rejected, and a request from another session or an earlier host generation never counts. The thinking value names the level the provider runs: `default` sends no level (`ReasoningSelection::Default`), so `model_options.thinking` resolves it to the catalog's `default_reasoning` when that is one of the model's levels and keeps `default` otherwise, and the model picker offers and preselects the same value through `model_options.reasoning_choices`. Before this rule the picker preselected the first listed level, which no provider had been asked to use.

`session.turn.cancel` and explicit task pause commit through the exchange owner.
An editor request can name the exact foreground it observed, including an idle
observation. A queued Stop revalidates its captured invocation before retiring
anything. An exact retry observes its original receipt. Stop can pass a command
waiting for native dispatch and can retire a task handoff waiting to send input.

Stop and native handoff serialize at the live dispatch boundary. Stop
retracts a provisional opening and restores the draft when it can prove that
handoff never occurred. Once native handoff occurred, the stopped exchange
retains its opening and any observed activity. The next send requires an
explicit user action. A late acceptance can settle its original invocation
without authorizing a resend.

The stop commit does not wait for the stopped provider's terminal events.
`HarnessBroker::owner_commit_stop` finishes the exchange as `Cancelled`, and
`Exchange::finish` settles every running turn in the host: `Turn::finish` ends
its streaming messages as `Interrupted` and gives prose that still has no role
the role its adapter would have assigned at the turn's end. The interrupted
response therefore leaves the transcript in the stop's own publication on every
provider. [Exchange content](timeline.md#exchange-content)

Stop freezes active child presentation, retires child launches and check inputs,
and collects the stopped provider work after the acknowledgement, while the
owner fences execution (`ExecutionState::Retiring`) and retains the stopped
turn.

A Stop ends a turn with the provider's own interrupt and with nothing else.
Forge never terminates or restarts a provider as a way to stop a turn, to end a
command the turn started, or to clear what a turn left behind. The provider
CLIs own the processes of the commands they run, and ending those processes is
the purpose of their interrupt. Earlier revisions terminated the provider
whenever a turn had run a shell command, a tool call was running, a background
terminal existed, the start or a steer was unanswered, or the provider was
still opening. Each rule was added for one provider's leftover process, and
together they restarted the provider on most Stops. Do not add such a rule
again: a process that outlives an interrupt is a defect to report to the
provider or to handle in its adapter's interrupt, not a reason to end the
provider. `ForegroundRetirement::Stop` in `exchange/driver.rs` carries the
route that `ExchangeDriver::step` chose:

- **Native interrupt.** Every Stop without child agents takes this route, in
  every state of the turn: sent or unsent, answered or not, with a tool call or
  a command running, with a steer the provider has not answered, and while the
  provider opens. `collect_failed_foreground` first registers the exchange as
  abandoned (`SessionExecution::abandon_exchange`) and then sends the
  provider's own interrupt (`cancel_exchange`). The execution actor chooses how
  to cancel from what the exchange holds, and records the choice as
  `provider.cancel.route`: a reservation or an attempt that never reached the
  provider is withdrawn without a provider call (`reservation_prevented`,
  `not_admitted`, `send_prevented`), and an invocation the provider holds gets
  the interrupt (`native_interrupt`), which first waits for the send's own
  confirmation. The actor releases an abandoned exchange's invocations when
  their native work ends, without the settlement commit a host waiter would
  make, because the owner already committed the exchange and nothing will read
  the turn's result. `failed_foreground_wake` then records
  `exchange.stop.interrupted`, drops the retained turn, and `restart_advance`
  reopens execution once the owner is idle. The provider process and its
  conversation stay in use, and the next prompt starts on them.
- **Child agents.** A root interrupt does not reach a child agent's session, so
  a Stop with managed children (`child_work`) or provider-native children
  (`native_child_work`) terminates the provider processes and the owner
  restarts the provider. This is the only Stop that terminates by design.
- **Path record.** Every Stop that has work to end records `exchange.stop.path`
  in the session log. `route` is `interrupt` or `terminate`, `stage` is the
  turn's `DispatchStage`, and `kind` lists what blocked an interrupt, which is
  only `child_work` or `native_child_work`. The record uses these three field
  names because the trace store keeps only allowlisted scalar fields.
- **Interrupt deadline.** The abandonment, the interrupt, and the release
  share `STOP_INTERRUPT_DEADLINE`, twenty seconds, the longest settlement grace
  any adapter allows. After `STOP_INTERRUPT_WARNING`, five seconds, the
  collection records `exchange.stop.interrupt.slow` and publishes the
  `stop_interrupt_slow` warning. An interrupt that fails, or that is still
  unanswered at the deadline, is an error and not a route: the collection
  publishes `stop_interrupt_failed` or `stop_interrupt_timeout` with error
  severity, naming the step it waited on (`abandon`, `cancel`, or `release`)
  and the cause, and fails every turn already queued behind the Stop with that
  text. The provider's state is then unknown, so the collection terminates its
  processes and `restart_after_failure` restarts it, as after any failed turn
  that leaves the provider's state unknown. `STOP_TERMINATION_DEADLINE`, thirty
  seconds, bounds that termination, and one that outlives it is reported as a
  failed stop cleanup.

The status never shows the interval an interrupt takes. The stop commit
finishes the exchange as `Cancelled` before the interrupt is sent, so the
session reads idle from the acknowledgement, and a prompt or task resume sent
afterwards reads `Working` at once while it waits for the collection behind
it. `a_stop_whose_interrupt_never_returns_reports_the_timeout` in
`service/tests/stop_backstop.rs` holds the mock provider's interrupt for the
whole deadline and requires exactly that sequence of statuses, the warning,
the timeout error, and the restart, in that order.

When the exchange's check and delegation obligations have settled, the indexed
Stop records an interruption under the original turn and closes the exchange as
`Cancelled` in the same transaction. A matching native receipt that arrives
after the acknowledgement supplies collection evidence for the turn while its
retained finish remains the fork cutoff.

These records explain a Stop that did not end its turn. Each keeps only
allowlisted scalar fields, and the cause text of a failure goes to the host
log as a `tracing` event beside it.

| Record | Fields | Meaning |
| --- | --- | --- |
| `exchange.stop.path` | `route`, `kind`, `stage` | The route the Stop chose and the send's progress. |
| `exchange.stop.interrupt.started` | `exchange_id` | The collection began interrupting this exchange. |
| `exchange.stop.interrupt.slow` | `stage`, `elapsed_ms` | Five seconds passed, with the step still waiting. |
| `exchange.stop.interrupt.finished` | `outcome`, `stage`, `elapsed_ms` | `settled`, `failed`, `timeout`, or why no interrupt was sent: `no_invocation`, `no_turn`, `scope_unreadable`. |
| `provider.cancel.route` | `kind`, `exchange_id`, `turn_id` | How the actor cancelled the exchange. |
| `provider.cancel.finished` | `kind`, `success` | The cancellation's result. |
| `provider.abandon.released` | `exchange_id` | The abandoned exchange's native work ended. |
| `provider.abandon.unproven` | `kind`, `state` | The actor could not prove the provider idle, with the failure and the terminal state it saw. |

Stop retires applicable workflow deliveries in the same commit as the
exchange outcome. Recovery honors that decision. When a task was active,
the task owner pauses it and constructs its next typed input on explicit
resume. A lost acknowledgement therefore cannot create a user queue copy
or change the task's authority.

A provider can also accept a task's first instruction and lose it to a Stop
before acting on it. `Task::unobserved_entry` returns that instruction until a
turn of the task has been observed, and `prepare_resume` in
`broker/plan_entry.rs` sends it again in place of the bare resume step. The
model may therefore see a plan or goal request twice, which costs less than a
resume that reaches a model with no request at all.

The deadline bounds only how long the next prompt can wait, because the
exchange is already `Cancelled` in the transcript when the interrupt is sent.
An abandoned exchange whose interrupt cannot be proven answers the release with
the cause instead of failing the session's observation, so the reported
interrupt failure and the restart that follows it are the only consequences.
Registering the abandonment before the interrupt is what guarantees that order.

A provider operation that fails collection reports its cause. Conversation
undo requires an existing provider checkpoint, which a stopped turn may not
have published.

The two halves of a termination, whether for child agents or after a failed
interrupt, run on different tasks. The collection revokes the
actor through `SessionExecution::begin_forced_stop`, so the session-execution
driver exits and drops its event stream. The spawned `collect_failed_foreground`
reaches `ProviderBridge::session_terminate_native` afterwards, and only that
call stops the relay. A provider that streams an event in between hands it to a
relay whose receiver is gone. The relay once treated that as a lost observer and
closed the binding itself. The graceful close failed on the process the stop
was killing, the relay kept the failure, and `retire_owner` reported it when
the restart retired the owner: "provider event delivery closed; cleanup:
provider ThreadClose failed: Transport". `restart_failed` then left the session
unavailable for its lifetime. `begin_forced_stop` therefore announces the stop
through the stream's `OwnerStop` before it cancels the driver, and the relay
ends cleanly when its receiver closes after that announcement
(`retire_closed_owner` in `provider/bridge.rs`). The forced termination owns
native collection. A termination that fails leaves the binding unretired, so
the restart's `retire_owner` closes it and a failure of that close still fails
the restart.

Collecting an exchange's native work installs an exchange fence in its `SessionExecution` (`collect_exchange`): the host stops scheduling attempts for that exchange, and a configuration replacement removes the fence only through `resume_exchange`, which proves the collection it names. A cancel can collect an exchange whose turn already completed natively, as `Ctrl-C` does when it reaches a turn that is still finalizing; natural completion then wins, the exchange stays complete, and a check result its turn started later continues it as a new foreground admission. The fence once outlived that collection, so the continuation's start retired its prepared submission and the turn failed as `provider_cancelled` with no cancellation in flight, which the editor reported as "provider execution cancelled". A prepared foreground reservation (`Driver::reserve_input` with `ReservationOrigin::PreparedForeground`) is the owner's admission of new work after the collected work settled, so it removes the fence once no attempt, reservation, or unfinished invocation of the exchange remains; while one does, the collection is still in progress and the fence refuses the new admission as well.

An execution control fingerprints the execution record it decided on without the scan-owned `progress` (`control_fence_digest` in `broker/execution.rs`), because the foreground rescans progress every five seconds: a `plan_complete` request that waited for its turn to end was otherwise refused as "execution control changed before commit", which failed the turn and paused the task. The commit keeps the stored progress unless the control computed progress of its own. Collection also stops plan-execution progress scans. A scan is ordinary foreground work, and a collecting command keeps the effect gate closed until it ends, so a scan requested after collection began stayed staged while finalization waited for its result; Ctrl-C with a pending approval then waited for the 30-second collection deadline. `ForegroundTransaction::next` therefore yields no `PlanScan` while `collection` is set, and the step ignores a tick that was already selected. A plan question staged by a finalizing planning turn is settlement work, like a plan submission, so `ForegroundJob::disposition` classifies it as `Settlement` so it runs behind a closed effect gate instead of waiting out the command's deadline. When the reducer settles a turn while an observation or scan read during the settlement commit has started work, the driver drops effects that never started and joins the running ones, publishing any output they forward, before it reports the turn finished.

Failure finalization settles every turn still `Running` as the exchange outcome after native cleanup joins (`Exchange::settle_running_turns`), because a terminal event that cleanup dropped will not arrive later; without that step the failure checkpoint rejected the exchange and left it finalizing. A Codex interrupt registered before `turn/start` is acknowledged waits for the acknowledgment, then interrupts the acknowledged turn.

Typed provider cancellation enters the same collection path for root and managed-child requests. A native interruption remains `TurnOutcome::Interrupted` after a settings change; finishing host cleanup cannot turn it into normal completion. `Completed { stop_reason: Normal }` alone permits automatic continuation. Token limits, request limits, and refusals retain their exact stop reason and stop automatic retry or task/agent continuation until the user authorizes more work. It stops retries and cancels unsent child submissions while retaining evidence for uncertain or accepted sends. Provider error text does not determine cancellation, and a child cleanup failure remains a failure that requires collection.

Changing workflow mode interrupts the provider and pauses the exchange, which keeps its request, plan, goal, and initial checkpoint. Task controls collect running work through the same parking. The next admission closes a parked exchange, so a control that leaves no current task, such as Clear, closes it before releasing control. Collection whose provider turn already completed instead leaves the exchange finalizing, with its final checkpoint deferred to that next admission. When the control leaves no current task, the task command therefore runs a follow-up cancellation settlement (`TaskStage::SettlingFinalization`) that captures the checkpoint and finishes the exchange before the control reports completion; otherwise the transcript showed **Saving exchange** until unrelated input arrived. A configuration change or task control that fails after its collection parked the exchange schedules no continuation, so the exchange once kept its collection, and the label the collection then had, with nothing running until the next Ctrl-C. Its failure path records the command in `ExchangeDriver::failed_parking_command`, and once no turn, queued turn, command, or retained stop remains, `ExchangeDriver::failed_parking_release` has `HarnessBroker::owner_fail_parked_exchange` close the exchange as failed, stating that the change that stopped the turn failed. A closed exchange that never started a provider turn is cancelled rather than reported as completed work. A parked continuation in which the model produced nothing, such as one `/goal pause` stopped before its provider answered, is deleted rather than closed: `Exchange::is_output_free_continuation` admits only an `ExchangeOpening::TaskContinuation` with no nodes, tool calls, check runs, checklist, or host edits, and `HarnessBroker::close_parked_exchange` removes it, so the next prompt draws no continuation notice above an empty `Thought 0s` heading. An exchange that a user prompt or a task start (`/goal …`, `/plan …`) opened always stays, with its start row. A cleanup or checkpoint failure leaves the exchange finalizing and blocks new admission, and Ctrl-C, new prompts, and goal resume retry finalization first. Every finalization path, including that retry, first calls `SqliteStore::require_settled_descendants`, which fails with a typed `DescendantUnsettled` naming the unsettled child exchange, its owner, its delegating parent, its state, and the missing obligation; the caller adds its operation, such as checkpoint save or rollback. Child admission and stop handling keep that guard satisfiable: no admitted task can wait behind a stopped child's authorization gate. Each finalization path also settles its children before asking for the checkpoint: normal completion parks while children run, cancellation collects them through its control transition, and failure settlement interrupts the failed exchange's children and services their completions. Startup recovery interrupts unfinished children without replay, so prior finalization then succeeds. Recovery cannot capture a checkpoint inside its storage transaction, so `SqliteStore::interrupt_detached_execution` leaves a running primary exchange that holds a baseline finalizing instead of finishing it; child exchanges and exchanges without a baseline still finish there. The outcome is cancelled when a cancellation had begun collecting the exchange, which the foreground records as `Exchange::cancellation_requested` together with the exchange's `ExchangeCollection`, and interrupted otherwise. `Exchange::start_turn` clears the flag when it adds a turn, because a stop describes only the turn it stopped: a check result delivered after a cancel continues the same exchange, and an exit during that later turn interrupts it. The host's shutdown stop on an editor exit is such a cancellation, so an exchange that the exit was stopping reopens cancelled even when the host ended before the stop settled; recovery once read only the label, which a reconfiguration's restart leaves as well, and interrupted it. `SessionController::new` then calls `HarnessBroker::settle_recovered_finalization` before its first snapshot, which runs the same finalization retry for every exchange recovery left finalizing. Without that step an exchange interrupted by host loss kept no closing checkpoint, and a recovered finalizing exchange showed **Saving exchange** until the next prompt. A capture that fails there stays on the exchange as its finalization error and does not fail session start. The per-exchange settlement is `storage::interrupt_detached_exchange`; `HarnessBroker::preview_session` applies it in memory with `DetachedSettlement::Outcome` when `SqliteStore::session_owner_live` finds no process holding the session's owner lock, so the Resume Session preview of a killed session shows the interrupted exchange that resuming shows rather than a clock measured to the preview instant. The terminal checkpoint and the exchange outcome commit together. When the host exits, Lua shows a reconnect error over the retained transcript, and only reopening Harness reconnects.

## Tasks and recovery

`Task` owns a private `TaskLifecycle`: Active, Suspended, or Finished. `WorkflowState` contains a planning, execution, or goal state, and each workflow defines its own phase enum. Plan has Draft and Review, Execute has Implement, Check, Resolve, and Verify, and Goal has only Work. Suspension preserves that phase, and read requests never settle tasks or clear waits.

The controller validates candidate updates before replacing the task and committing its dependent artifacts. Artifact snapshots remain available for the plan, timeline, and transport adapters, but consumers cannot obtain a mutable borrow of the live task. Loading a task also validates its workflow against the serialized phase and lifecycle summary.

Gate phases contain an `ExecutionContract` whose private construction requires an accepted revision and a workspace baseline. Verify additionally requires accepted manual actions and passing automated evidence for that revision. `SuspensionReason` distinguishes user pause, no progress, total exchange exhaustion, provider limits, and reported failures while retaining the workflow variant.

Goal completion and blocking tools acknowledge a pending request in the invocation's retained host-effect batch. They do not change the task during live publication. The collected-result path requires normal native completion and current task authority before applying Goal evidence; explicit stop or non-normal completion cannot authorize a terminal Goal transition. The observation receipt deduplicates the finishing turn and retains the reported explanation. Disposable state version 21 separates this meaning from older live Goal receipts.

Control mutations require the exact `TaskPermit` revision. Turn progress uses a separate observation fence that survives legal phase handoffs and changes on user control or explicit recovery. This lets turns contribute to the exchange across phase changes while preventing late callbacks from affecting a resumed task. `TaskTurnId` deduplicates observations, and terminal outcomes retain the stable task identity.

`TaskNextAction` derives provider work, local checks, or a wait from the current lifecycle and phase. Durable continuations use a `TaskWork` enum: Provider carries an instruction, and Checks carries no synthetic prompt. A continuation identifies its exact completed source exchange, so a newer chat exchange cannot strand it. Resuming Check reserves local work instead of starting a provider turn.

Workflow changes never enable writing or widen filesystem scope. When an access change restarts and resumes work, Harness tells the model the previous and current approval modes and asks it to inspect interrupted operations before retrying.

Restart recovery keeps committed phases and completion evidence. Explicit
resume reactivates the retained task and uses its saved typed entry or
continuation. Recovery revalidates the task revision against the admitted
turn's input identity. A live delivery failure reports its original provider
cause and leaves continuation authority with the task owner.

New conversations start in Ask; current conversations retain their explicit approval mode, including across Plan â†’ Execute. The plan-review answer to "How should execution handle tool approval?" is such an explicit choice. Entry admission commits it to the session through the same permission authority as `/allow` and publishes the configuration, so Implement continuations, Verify, and resumed phases run under it, the winbar shows it, and a later `/ask` replaces it. Only the executor model stays a per-invocation `TaskInvocationConfiguration` override. When approval was also an override of the entry turn alone, continuations reverted to the pre-acceptance mode and raised review popups the user had already declined. Database replacement discards obsolete task state rather than reconstructing it. The current task decoder validates phase payloads instead of guessing transitions from an older representation.

After exclusive runtime ownership is acquired, recovery also settles detached background tools inside already-completed exchanges. It preserves the foreground outcome, output, and last observed duration. On a fresh Copilot binding, native history is checked for unmatched tool calls; only a verified incomplete suffix can be truncated, and the retained prefix is checked again before new input is sent. Copilot never records a completion for a call that an abort interrupted, such as an interrupted shell command, although the abort closes that call's turn and the conversation continues after it. Such a call is settled history rather than a suffix: counting it once rejected every later resume of the session, because the conversation after it could not be truncated. The repaired session's provider prompt cautions that prior actions may have completed and must be inspected before repeating writes. Successful recovery does not emit an editor warning; ambiguous history blocks admission rather than discarding completed work.

## Plan generation

The broker owns plan generation as one bounded continuation loop for every backend. Each turn can apply plan edits to the canonical document or submit the plan. An eligible exchange that closes without a submission can reserve another exchange. Every question a planning turn asks is required: `question_ask` waits for its answers in Plan mode whatever its `wait` argument, and the tool watchdog gives that wait no deadline. An asynchronous question let the planner end its turn with the question unanswered, and successor exchanges with nothing to plan from then ran the loop into its no-progress limit. A required question stops execution while preserving the continuation, and the stop does not count as a failed progress attempt, even when the user answers before the turn finishes settling. A typed prompt after the loop has stopped at a limit runs as a conversation turn, so the model reads it, and `/plan retry` resumes planning with it in the conversation. A prompt that admission still refuses, such as a bare permission command or a typed answer while a question needs its explicit source, raises `PromptRefused` from `normalize_foreground_interaction`; `admit_prepared_foreground` answers it as a rejected command with the `prompt_refused` code, so no turn starts, fails, or restarts the provider, and `InputExecutionResult::Refused` leaves the queue entry failed with the refusal's reason instead of `Provider did not confirm message acceptance`. The refusal does not pause the task. An interrupt or host stop ends a waiting question with its turn, because the provider keeps no pending tool call across either; `HarnessBroker::retire_stopped_questions` retires it and adds a `Question lost` transcript row that names the question and says to type the answer and run `/task resume`. It adds the row only for a question whose task is still current: a control that clears the task, such as `/plan cancel`, ends the question with the task, and advice to resume would name a task that no longer exists. `ContinuationBudget` uses a default total allowance of 20 exchanges and stops after five consecutive exchanges without observable progress. Plan acceptance carries consumed allowance into Execute; review revisions do not replenish the total allowance. Explicit resume or retry resets the continuation allowance while retaining task history.

Execution compares saved workspace checkpoints and plan document versions when observing progress. Phase changes, reads, failed edits, and repeated findings do not reset its no-progress count; new completed verification evidence can advance a manual verification attempt. Local check operations and human waits do not spend the exchange allowance. The native task summary supplies workflow, phase, and status to the winbar, so Lua does not reconstruct lifecycle state from artifact records.

`PlanStateMachine` validates plan transitions. `PlanQuestionLedger` records answers, skips, and withdrawals by both provider ID and content digest, so a resolved decision cannot reopen when a provider retries with a different ID. Automatic retries and goal continuations admit new exchanges without synthetic user prompts, so each attempt keeps its own metrics.

The scheduler checks that the source exchange is complete before offering its
recorded task successor. Once eligible, the successor can start before queued
follow-ups. Adding or editing a follow-up leaves the task's reserved instruction
intact, so it can still act on the completed exchange's evidence.

## Context and compaction

The broker reads the observation timestamp and native turn address before
moving its compaction record to the receiving exchange or session. Both
foreground and idle dispatch preserve the observation's original owner.

Provider usage normalizes into durable `ContextUsage`. `AutoCompaction` is a per-session policy with an enabled flag and a token threshold. It is off for ordinary sessions, and Background sessions enable it at 128,000 tokens. It runs after completed provider work and never estimates tokens from bytes. The threshold compares with `ContextUsage.used`, the latest request's context occupancy, not the summed input of every request in a turn, so a tool-using turn can report more input than the context holds without becoming due. `AutoCompaction::validate` rejects a threshold at or above the reported capacity, and `compaction_threshold.lua` offers only presets below that capacity so cycling past the smallest preset cannot wrap to an invalid one.
The `/context` request reads outside prompt admission. The coordinator takes a
committed history snapshot for window usage and read evidence, then releases the
history handle before querying the exact live provider binding. MCP expansion
carries that binding and the applied resource revision. A reply from a retired
binding or superseded selection cannot add catalog details to the open panel.


Indexed automatic compaction seeks the newest started turn in the latest local
exchange. It checks current compaction metadata in that exchange and records
the once-per-turn decision before dispatch. Selection leaves transcript content
and compaction summaries in their streams.

When a manual compaction stops a turn, indexed history records the attempt
inside the parked exchange before dispatch. Provider notifications and the
terminal result update that same item. Exchange recovery restores its position
between the stopped turn and the restart.

During a live indexed exchange, provider-initiated compaction appends at the
verified source tail. An observation that names an admitted turn keeps that
turn as its owner even when a newer turn has started. Later observations keep
the original row and commit any summary stream with the corresponding event.

`Compaction` is a separate lifecycle with an operation identity, observed start and completion, and an outcome. Its after-compaction token count is accepted only once the provider confirms completion, and a turn that ends first records an unconfirmed outcome. `native_compact` gates manual `/compact`, which uses Codex `thread/compact/start` or Copilot `session.history.compact` and creates no user exchange. The sole stream returned by `thread_open` remains attached across turns for provider-initiated compaction. Manual `thread_compact` requires settled foreground work and correlated completion evidence; its result carries an observation watermark. `HarnessBroker::commit_owned_compaction` starts from the attempt's row as notifications left it, so a result that omits token figures keeps the ones the notifications reported, and the result's own fields win where both exist. A provider that declines the request returns a failed compaction whose `CompactionResult::provider_explanation` holds its sanitized words, such as Copilot's "Nothing to compact." or Claude Code's "Not enough messages to compact."; the command then fails with `ContextCompactionFailure::Declined` (`compaction_declined`), and both the row and the notice show those words instead of a normalized `Transport` category. A provider's terminal answer that is not a confirmed compaction, whether declined, failed, unconfirmed, or overtaken by an authority change, leaves `ContextCompactionRun` in its `Unsuccessful` stage with the failure and reports `CompactionProgress::Unsuccessful`. `NativeCommandRun` completes that exactly as it completes `Committed`, through `prepare_completion` and the replacement turn of the exchange the collection stopped, and only then finishes the command with `NativeCommandProgress::CompactionUnsuccessful`, which the owner reports as `CommandFailure::Compaction`. Failing the command at the provider's answer left the stopped turn paused with nothing to resume it; only a deadline or lost worker observation, where the native side may still be compacting, still fails the command before any turn is handed back. A queued `/compact` input (`InputDelivery`) still fails its input on an unsuccessful answer, because it reports through the input rather than through a command outcome.

`/compact` during a turn follows the configuration restart described under [Commands and operations](#commands-and-operations): the owner collects the turn, compacts, and resumes the same exchange. `ContextCompactionRun::update` passes the exchange the collection stopped to `HarnessBroker::prepare_owned_compaction`, which records the attempt as an `ExchangeNode::Compaction` inside that still-running exchange instead of as a session event, and clears its `ExchangeCollection` label because the collection has finished. The heading therefore reads `Compacting`, since `Exchange::activity` follows a Running compaction node, rather than the stopped turn's label for the length of the compaction. `heading_compaction` in the projection gives the heading the compaction's own interval, from its start to now or to its end, which is what the status row counts; the stopped turn's clock is paused and would hold the heading at the second the turn stopped. The heading advances between host events the way a running turn's does: the editor synchronizes again after each `activity_due_in_ms`, and `SessionPresentation::sync` redraws the headings of the timeline's ticking entries. `heading_clock_runs` decides which headings count, the execution clock or a Running compaction, for the timeline's `ticking` set, `timing_blocks`, and `timing_label_due` alike; reading only the execution clock left the heading at `Compacting 0s` while the status row counted, because a fresh projection gave the right figure but no refresh ever drew it. `SessionPhase::Compacting::turn_waiting` says whether an unfinished exchange's turn waits for the compaction; the editor's `activity.turn_awaited` reads it, so a compaction between turns, such as one while a plan waits in review, keeps the winbar at `plan · review` instead of the draft label a pending planning turn gets. It also keeps a completed manual compaction on the heading while the exchange waits, paused, for its replay, until a turn starts after the compaction began, so the heading never reads `Paused` between the compaction and the restart; the row sits above the output the resumed turn appends; and the projection appends `turn ran again` to a completed manual compaction that a later turn of the same exchange followed. A session-wide row placed the replayed output above the compaction, and an attempt that failed left the collection label, so the heading read `Stopping` until the next prompt.

Codex runs `thread/compact/start` as an ordinary turn on the compacted thread. While its normalizer is bound to the compaction's `SessionOperation`, that turn belongs to the operation: it admits no host invocation, its turn and item notifications contribute only thread-level facts, and an error on it settles the attempt as failed. Admitting it as an invocation would publish activity under a scope Harness never created, which `validate_native_event` rejects as an ownership conflict. The native `contextCompaction` item also takes the host operation ID as its compaction ID, so the host attempt and native progress settle one record. Every adapter keeps this rule: Claude names its `/compact` attempt after the operation ID rather than after the input frame's uuid, and Copilot's `CompactionMonitor` maps the native start notification onto the operation ID, so a second identity would draw a second row for one compaction. A manual compaction releases the binding afterward, so later provider-initiated compaction keeps its native identity. Because `SessionPhase::Compacting` follows any Running compaction record, an attempt that ends without completion evidence, through a failed result, unconfirmed evidence, or lost worker observation, marks every Running root-thread compaction Unconfirmed. The `provider.observation_failed` trace records the failing stage as `error_code` and the normalized `ObservationFailure` as `kind`, because the trace policy drops free-form error text.

## Rollback

The `/undo` picker names the last exchange to keep. The controller sends the next current exchange as the host's first removal, so that exchange supplies the rollback availability, the file checkpoint, and the prompt to return. **Before first exchange** supplies the first current exchange as the removal boundary. Both rollback scopes use the latest exchange identity from the list to reject a selection whose history has advanced.

`/undo` offers conversation-only rollback, or rollback with file restoration when a checkpoint exists. The interaction list opens during a running turn as well, and lists every current exchange, the running one and a paused goal's parked exchange included. Every request the picker sends before a rollback is confirmed is served without the execution permit: `session.exchange.list`, `session.exchange.rollback.preview`, and the status read of `session.exchange.recovery` are `BrokerObserver::query` reads, and preparation, application, and the recovery actions are owner commands. A status read that reached `HarnessBroker::dispatch_stream` instead was refused by `acquire_request_broker` with "This operation requires a settled session" whenever a turn ran, which made `/undo` fail before its list opened. Every rollback command except undoing a file restore collects active execution before it reads history (`RollbackCommand::requires_collection`), which includes preparing a files preview: the preview compares the workspace with the retained history's closing checkpoint, and a running or paused exchange has written none. Preparation once skipped that collection, so a paused goal's open exchange made every files rollback fail with "rollback authority changed; prepare again". Choosing **Conversation and files** therefore stops a running turn before the preview appears, and the scope's description says so; the preview's Cancel then says that the turn already stopped and that nothing was rolled back. **Conversation only** has no preview, so the turn stops only when the user chooses it. Rollback then rewinds the provider conversation natively and restores the reverted prompt to the composer when the user wrote it.

The task survives a rollback that keeps its start. `rollback_keeps_task` compares the task's creation time with the retained exchanges: a retained exchange created at or after the task means its start stays, so `SessionTaskController::commit_rollback` keeps the task, and pauses it only when its status is `Running`, that is, when it would otherwise continue by itself; a task waiting for the user, such as a plan in review, stays exactly as it was. Otherwise the rollback removed the start and clears the task without recording a finish row. The same rule applied to each plan's creation time decides which plans the rollback removed: `commit_rollback` records every such plan as cancelled, so the snapshot's artifact list and the winbar count drop an accepted plan whose execution is the current task, or whose execution already completed, as they drop a plan cleared in review. Task and compaction notices owned by a rolled-back exchange leave the transcript with that exchange. The session name and derived fork marker still come from session metadata.

Harness never rebuilds a conversation by replaying retained exchange records into a fresh provider session, because those records include full tool output and a long session exceeds the model's context limit in a single prompt. Rollback therefore keeps the provider session and calls `ThreadRewind`, which discards every native turn after one checkpoint. Providers that support rewind report native checkpoints in finished turn results, including cancelled, interrupted, and failed turns where the runtime provides a checkpoint; completion settlement also copies it into the exchange's `provider_checkpoint_id`. `Exchange::native_checkpoint` reads the newest turn result first, because an interaction that ended by cancellation, an interrupt, `/task clear`, or a failure never reaches completion settlement, and reading only the settled field refused every rollback to the interaction after it. `rewind_target` in `exchange/rollback.rs` selects the checkpoint of the last retained exchange through `NativeBoundary::after`, the rule forking uses too. A retained exchange with provider turns but no checkpoint has no safe boundary, so rollback rejects it. The same function names every refusal before anything changes: `session.exchange.list` carries it as `rollback_unavailable` on each exchange it applies to, the `/undo` picker shows it on the destination immediately before that exchange and offers no scope for it, and preparing a files preview rejects it before the user confirms a restore. Codex maps the rewind to `thread/revert` before the turn after the checkpoint, and Copilot to `history.truncate` at the first primary `user.message` after it. Claude Code sends `rewind_conversation` to its idle process when its binding knows the first discarded prompt. When it cannot locate that prompt, it resumes at the checkpoint with `--resume-session-at`. Claude Code has no transcript entry before the first interaction, so its capability declares `conversation_rewind_requires_checkpoint`, and the first interaction is listed as unavailable instead of failing after confirmation with an interrupted restore. Claude also declares `conversation_rewind_stops_at_compaction`: a compaction boundary starts a new transcript chain, and the CLI resumes only at an entry of the chain it loads, so `rewind_target` refuses a checkpoint recorded before a compaction that may have replaced it. The compaction is either a row of an exchange or a session row, and it counts when it started at or after the end of the kept exchange's checkpointed turn; a compaction that stopped a turn which then ran again precedes that exchange's checkpoint and leaves it resumable. Antigravity's ACP integration lacks the `NativeConversationRewind` capability: the editor reports rollback as unsupported and the host rejects it before changing anything.

The rewind is idempotent, because an absent successor turn makes it a successful no-op, so a failed or uncertain attempt leaves history uncommitted and undo repeats the same request. File restoration stays with Harness checkpoints: `RollbackEffect::run` restores files under their journal first and rewinds afterward. A rewind failure after restoration leaves the journal incomplete, and restore recovery repeats both steps. That failure is `RollbackFailure::ConversationNotRewound`, whose message says that the files were restored and the conversation was not, and names **Continue interrupted restore** and **Restore pre-restore files** as the ways out; continuing the restore reports the same message when the rewind fails again. The journal reads incomplete for the whole restore, from the first file write until `commit_rollback_effect` marks it complete after the rewind, and a Claude Code rewind that resumes at a checkpoint can take seconds. An incomplete journal alone therefore cannot distinguish a running restore from an interrupted one, so `prepare_rollback_effect` takes a `RunningRestoreClaim` before the worker starts, the effect result carries it, and the commit releases it only after it completes or abandons the journal. `RestoreJournal::interrupted`, which feeds the snapshot's `restore_recovery`, and the recovery status's `pending` both exclude a claimed journal; a session's owner lives in one process, so a claim is process-local. While a rollback runs, the editor shows its own progress notice from the confirmation until the host answers, and a paused queue keeps its heading. When no current exchange remains, the commit also returns a session named automatically after its first prompt to unnamed, as a retraction of that prompt does. The rolled-back exchanges keep their records, so `stage_interaction_for_turn` names an unnamed session from a prompt that no current exchange precedes, not only from the session's first exchange ever; otherwise the session stayed unnamed after the returned prompt ran again. Neither step undoes command, network, or other tool side effects. A task start or continuation carries Harness-authored instructions, so the transcript and the `/undo` picker show only its notice, such as `Execution started: <title>` or `The task was resumed`. Rolling back a goal or plan start returns the command that started it to the composer: `/goal <objective>`, since the objective is the goal's title, or `/plan <request>`. A plan's title holds only the request's first line, so `session.exchange.list` names the command as `task_command` on each task start (`ExchangeRollbackReview`), reading the request from the newest plan created at or before the exchange. Execution starts and continuations leave the composer untouched. The `harness_session_*` model tools read the same history: `harness_session_exchange_list` omits rolled-back exchanges, a direct read or search result from one carries `history: rolled_back`, and a task opening appears under the `harness` role, so a model asked how many messages the user sent does not count Harness notices or discarded turns. A failed rollback is reported as a notice and kept in `:messages`. Rolled-back exchanges leave the timeline but keep their records. Sessions outside Git cannot be restored, so enabling writes there requires confirmation.

## Out of scope

Harness adds providers only through the typed `Backend` contract and never scrapes terminals. The broker runs per Neovim process, so controlling a session from another editor would need a shared daemon with stronger lease coordination. Provider-local hooks and command policies can still reject a tool under Harness Allow, because backend-native policy stays authoritative outside the Harness protocol.


## Question ownership

`QuestionController` records each question operation, its exact response
revision, and its authored delivery intent in one transaction. The writer also
updates the current display rows in `question`, `question_option`, and
`question_message`. Saved timeline readers open those rows and their pinned
stream ranges. A fork keeps the question versions reached from its turn
manifest. Independent SQLite connections serialize live question mutations with
immediate transactions.

Each foreground input captures the current open questions before provider
submission, including their tool IDs and content revisions. The typed prompt
places these in `pending_questions` and adds an instruction to reconcile them
with the latest message and configuration. The assistant withdraws decisions
that have become unnecessary while retaining questions that still need
information or authorization. An empty snapshot clears an earlier reminder.

The question picker owns unsubmitted answer drafts by session, question identity,
and content revision. Confirming an intermediate answer advances locally. Confirming
the last unanswered question submits `session.question.answer_batch`. The host
decodes the batch at admission and transfers the validated decisions to the session
owner, which checks current question revisions and applies the complete set in one
transaction. It retains one exact retry receipt and publishes one question snapshot.
A stale or invalid entry rolls back
the entire set. Clarification and historical corrections retain their separate paths.

Batch commits group message-delivered replies by task attribution. Each group retains
all its question identities and answers in one outbox entry and sends them together
to the provider. Database bootstrap creates and validates the question tables
before starting owners; opening a question controller never repairs missing schema.
Waiting tools observe the committed set through their existing
answer destination and do not also receive message delivery.

The exchange owner considers the question outbox after eligible user steers. It
records admitted replies against their turn and applies acceptance to the exact
addressed reply. A deferred or paused follow-up can stay in the user queue
while a reply steers the active turn. Restart resolves question work through the
owning workflow. Ctrl-C ends the waiting tool and preserves replies the user
already committed for the next eligible turn.

The question picker sends Ask through the question command with the question's
identity and revision. An Ask tied to a planning or interaction question set keeps
its selected discussion model and source. The question system records that input
and its retry receipt before delivering it. When an explicit Continue consumes
an interaction's answered set, it commits the reserved instruction alongside
the consumed feedback. Taskless Continue uses that reservation for a single
provider start. An active task keeps its continuation in task state.

The question tools own their usage guidance; general prompts do not duplicate it.
`question_ask` defaults to returning Harness-generated question IDs immediately,
while answers arrive through normal user-input delivery; in a planning turn it always
waits, as with `wait: true`. With `wait: true`, it
keeps the tool call pending until every requested question is answered or withdrawn.
These questions appear as required, but do not trigger provider cleanup or a second
chat continuation. The tool returns their resolved records directly. Its live registration ends on completion or
cancellation; a later answer without a waiting tool uses ordinary message delivery.
The transcript reads question rows from the question store and places them after
the call that asked them. A live update fetches current question records by
session and exchange (`HarnessBroker::live_question_rows`). The
owner redraws the unfinished exchange as soon as it commits a question change, before it
acknowledges the change (`exchange::question_input::present_question_change`, which takes no broker lock because a caller may hold the broker while it awaits the acknowledgement), because a waiting
`question_ask` hands the answer to the provider without any provider event to redraw it. An
answer accepted while the asking turn still runs therefore reads as answered at once; live
updates once carried the previous frame's rows forward, and `Questions · 0/1 answered`
stood beside a turn that was already using the answer until the next full snapshot.
When a wait ends without returning its answers, because the tool was cancelled, including
after it reported them, or because the owner closed, the owner moves every unreturned
answer to the outbox. A committed question change wakes delivery. A closing owner
leaves the replies in the outbox for its successor to reconcile.
The model supplies neither question IDs nor mutation operation IDs. Existing IDs
and revisions select questions for replies, revisions, and withdrawals.

Legacy required questions stop active provider work through the shared cleanup
boundary and block automatic input and checks. Answers and clarification can run
discussion-only turns with writes disabled; task continuation waits for required
resolution and outstanding answer delivery.
Exchange completion retains questions. Task cancellation/replacement retires its
pending questions, and late answers cannot target the replacement task.

A legacy required question in plain chat retains one continuation for its original
exchange. Once required decisions resolve, the input worker admits user responses
first and then queues that continuation through the same journal. It cannot steer
into a read-only discussion turn or replay after acknowledgment. An optional
answer never creates a continuation for completed work. Ordinary idle discussion
starts its own exchange. A required tool answer whose native waiter has ended can
continue the original exchange while it remains the latest and the original task
still owns the answer. Indexed history retains the previous close for earlier forks
and binds the new turn to the recorded answer.
Cancellation revokes unfinished chat continuations and retires their required
questions. Optional chat questions remain answerable after cancellation or normal
completion; late answers enter discussion without resuming the original work.

### UI observation subscriptions

Terminal inventories arrive through normalized provider events. Check catalog views subscribe to `checks_changed`, emitted after committed check updates, so ordinary streamed text does not reload the catalog. Resource toggles subscribe before command admission, match completion by operation identity, and perform one durable read after the receipt to cover attachment races. They do not repeatedly query settings. Host exits and failed requests provide connection diagnostics; the UI does not send health heartbeat queries. Local animation clocks, operation deadlines, and delayed retries after an actual failed request remain separate from state observation.

Picker `on_dispose` releases owned subscriptions on every close, including confirmation and silent replacement. `on_close(resume, reason)` remains the optional user-workflow callback; `reason` is `"user"` only for the user's own close key and `"programmatic"` for every other close, including replacement by `Picker.open`, so an owner can tell a dismissal from a displacement. `Picker.when_idle` runs a callback once no picker is open.

LSP requests observe cancellation, scope lease release, and tool-selection revisions through watch notifications. Structural analysis also observes the pending request lifetime, so dropping an editor request cancels its analysis without a periodic map lookup. Check workers consume the owner's cancellation stream and publish output only after new bytes arrive; the existing output coalescing delay does not wake or rewrite idle progress.
