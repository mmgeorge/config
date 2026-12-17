# Harness sessions and tasks

An agent session that loses a prompt, replays a write after a crash, or lets the editor guess its lifecycle state cannot be trusted with a repository. Harness therefore keeps sessions, exchanges, tasks, goals, and recovery state in Rust. Lua presents that state and captures explicit user intent, and it never decides a lifecycle transition itself.

Each operation keeps its own error type until it crosses into Harness orchestration. At that boundary, `HarnessError` records the failure as a typed variant. Callers use `kind()` to inspect the failure through operation descriptions and `into_kind()` when recovery needs the owned payload. Reserve text rejections for failures that share the same recovery and response behavior. Keep causes available for diagnostics.

This chapter covers the session lifecycle, from process ownership through input delivery, cancellation, and recovery. Read the related chapters for neighboring concerns:

| Concern | Chapter |
| --- | --- |
| Approvals, access scopes, and shell analysis | [Permissions](permissions.md) |
| Delegated child conversations and session inspection tools | [Child agents](child-agents.md) |
| Transcript rendering, status, and metrics | [Timeline and presentation](timeline.md) |
| Provider transports and capabilities | [Providers](providers.md) |
| Plans, review, and checks | [Planning](planning.md), [Plan review](plan-review.md), and [Project checks](project-checks.md) |

## Diagnostic ownership

When work and cleanup both fail, Harness keeps the work error for recovery
decisions and attaches independent failures in order. A single Rust source
chain describes only the primary branch. Render the aggregate at the report
boundary and stop at provider and native configuration diagnostics. Their
underlying parser and transport errors can contain private input.

Harness opens a trace through `forge_harness::trace::open`. For a new writer it reads the saved level, acquires a state lease and supplies the leased directory and preference writer to `forge-trace`. The trace writer shares one queue per canonical data root, keeps the lease through its final drain and never opens the history database. See [Protocol trace](../debugging.md#protocol-trace) for level selection, redaction and log paths.

The host passes its provider catalog to `HarnessService` at construction. The session runtime shares those definitions with brokers, child agents, saved reads, settings validation and generation. Session records keep the selected provider ID. They never persist a catalog or adapter handle. Harness tests use `forge-test` to pair those same declarations with the scripted provider. Only the native adapters and their integration tests need the native constructors.

## Terms

A **session** is one durable conversation with its settings and history. An **exchange** covers one admitted request from admission to resolution. A **turn** is one host-admitted provider response cycle inside an exchange, identified before native acknowledgement, so an exchange can contain several turns. A **task** is the durable owner of a Plan, Implement, or Goal workflow in the session's `active_task` slot. Its `TaskId` survives Plan becoming Implement, while `TaskRevision` changes whenever control admission changes.

The exchange owner (`ExchangeDriver`) uses the following terms, each with one meaning. Code names follow them, while stable failure codes such as `execution_collection_timeout` keep their original spellings, because the editor matches on them.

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

### Live publication

`SessionPublications` (`exchange/publication.rs`) queues sequenced notifications in memory under the current owner's epoch. The delivery worker offers one frame at a time on the attached transport. The queue remembers producer identities within the epoch so a repeated command result or question revision reuses its original sequence. An interrupted offer has uncertain admission and is removed from the delivery queue. A replacement owner starts a new epoch and derives its snapshot from the saved domain state.

`document_changed` normally carries an unsequenced wake for a newer transcript revision. The owner merges wakes so a newer document revision can retain its latest status. Delivery waits for earlier sequenced notifications and any snapshot lease to clear before sending a wake. A hand-off wake enters the ordered queue so the editor sees its status before the next exchange changes the document.

## Terminal task requests

`goal_complete`, `goal_blocked`, and `plan_complete` acknowledge intent during the current invocation. They leave the workflow unchanged while the provider delivers its final response. A host-owned terminal receipt binds intent to the dispatched task revision and invocation. The shared mutation seal closes new task mutations, native permission requests, check starts, and child work; read-only inspection, exact retries, final output, collection, and explicit cancellation remain available.

For Goal completion and blocking, turn settlement records the checked request on the task. Exchange close checks that the request still belongs to that task and that its turn and the final turn both finished normally. It commits the outcome and its receipt with the exchange. An accepted completion or blocking request creates no continuation.

For implementation completion, the broker compares the current workspace and
accepted revision with the versions captured by `plan_complete` before committing
the close. If that check refuses completion, the task keeps its accepted
revision and the normal continuation rules still apply. When those rules admit
another exchange, its input tells the model why completion was refused.

The finalizer requires normal native completion, successful collection, reconciled callbacks, current task authority, and current workflow evidence. It records Goal workspace evidence and any explicit terminal disposition in the task observation transaction. Automatic allowance accounting uses the later exchange close. A Goal completion that Harness cannot certify is refused, not failed: when another owner (typically a check run the model started and left collecting) holds the workspace reservation when the turn ends, the finalizer settles the request with an ordinary continuation decision. The goal stays active, the terminal receipt records that decision, and the continuation input carries a `GoalCompletionRefused` notice with the reason, so the model learns why on its next turn. The next goal continuation waits for its owning exchange to close. A direct user prompt can steer or start another turn while the check owner collects its result. A Goal or Implement task that becomes blocked or stalls records a `TaskAdvancement` row naming the cause and the `/task resume` and `/task clear` commands. While it stays blocked, `SessionPhase::blocked_by` replaces the idle phase with `SessionPhase::Blocked`, whose reason comes from `Task::blocked_cause`; both texts use `SuspensionReason::blocked_cause`, so the status split and the row name the same cause. Only an idle phase yields, so a stopping turn or queued input handing off to its turn keeps its own status. `SessionPhase::paused` follows the same rule for a paused task: only a phase in which nothing runs becomes `Paused`, so a turn that runs while its task is paused, such as an ordinary prompt in a session whose plan a restart paused, keeps `Working` with its clock and interrupt hint, and an open exchange with outstanding children or checks keeps `Working` between turns. A busy workspace still yields unprotected progress evidence, so the check result that is about to arrive starts the next turn instead of being retired with a failed exchange. Implement settlement commits conformance, the implementation report, and task retirement together. A stale completion receipt leaves the task available to continue under its current accepted revision. Goal receipts retain the committed projection so a lost publication acknowledgement can restore the effect ledger without replaying the task mutation.

When a submission qualifies for automatic approval, Forge records the submitting invocation and the exact plan digest with the new revision. The tool acknowledges that decision after the write commits. The exchange owner installs the implementation task at normal close, after checking the approved digest and workspace sources. It uses the session's current tool approval mode, so a permission change after submission does not cancel approval or carry the old mode into implementation.

Explicit review approval records the reviewed revision and chosen settings. If a planning exchange is open, the command acknowledges the decision and the exchange applies it at normal close. If idle, Harness applies the decision without opening an empty exchange. Approval never requests a provider stop. Harness checks the reviewed revision and workspace sources again before installation. Later edits require fresh approval.

A foreground that fails for any reason releases its host settlement fence once native cleanup and every publication job have joined. Nothing replays a failed foreground's host effects, and durable stores already hold whatever an interrupted effect committed, so a host effect left ambiguous or unpublished is reported as a secondary failure rather than retained. Retaining the fence would refuse every later prompt with "prior host settlement is still pending" until the editor restarted. When the broker reports a foreground failure, the task controller checks the turn's observation permit in the task transaction before failing a planning draft or pausing running work. If the task has since accepted a new amendment, the submitting turn's failure remains in the exchange and the pending entry can still run.

Uncommitted receipts recovered after an owner restart cannot stand in for collected native evidence. Recovery rejects their advancement and pauses only their original still-active task for explicit recovery. A committed receipt remains committed. Task recovery uses the admitted turn and its saved workflow evidence. A missing provider acknowledgement does not authorize another send. Opening a database checks its version and all required tables before session startup; an incomplete matching-version schema is rejected without repair. Owner startup failures retain their cause in unavailable activity and reject new prompts, and the UI displays that cause while preserving the draft. Leased cleanup skips and reports live owners and leaves persistent settings outside the cleanup scope.

## Process and session ownership

`forge-harness-service` translates editor requests into operations on one
`forge_harness::service::SessionRuntime`. The host normalizes question batches
and task commands before choosing an execution lane. It carries the prepared
question and the exact session handle through admission. The service routes
document, saved-history and provider requests and assembles initialization,
lease-conflict and command responses. A preview or transcript read takes a
`SessionHistory` guard through response publication without opening a session
owner. The repository read queue encodes previews, and a blocking worker
encodes transcript snapshots and details.

Harness retains the controller map, per-session broker locks, worker tasks and
provider fork gates. A document operation keeps its selected controller and
admission guard while it reads or changes the view. For a child or rollback
command, Harness commits the operation before handing the result to the
service. `PendingCommandReply` retains admission until the service publishes
the response on the control lane, so shutdown cannot close the owner between
commit and publication.

When `:ForgeHarnessNew` receives a prompt file, Neovim reads it before asking the
host for a session. The first message waits for that session's transcript and
composer to finish opening, then uses ordinary input admission for that session
even if the user has selected another tab. Closing the new tab before it is ready
cancels the automatic send. Typing a draft in its composer prevents the file
from replacing it.

The `session.list` response includes artifact counts for both loaded and saved
sessions. The history store groups plan records by session in one SQLite query
and excludes cancelled, rejected, and unpublished plans, as the artifact list
does. The picker reads the counts without opening plan documents or requesting
each session's state.

The list also reports whether each session has an exchange, inherited history,
or a queued prompt. The history store checks indexed ownership without reading
exchange contents. Both picker scopes hide empty rows except for other local
owners, which remain available to reopen or unload.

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
Review threads have independent archive state. The review store names each
contributing session and exchange, but archiving a card neither changes
session membership nor interrupts a turn.

`/sessions` and provider switching share the session picker. Its selection
handler receives the selected row, action, and tab destination. The picker
restores Normal mode when it closes for an accepted session selection. The
provider switch filters rows by destination provider and worktree. Selection
uses the live resume flow regardless of the row's last observed activity.
Both selection keys focus an existing tab for the session. If that tab shows
saved history or an unavailable owner, the resume runs in that tab. When
the host reports a lease held by another editor, the destination tab receives the
saved transcript. `c-r` explicitly retries the same session. An explicit
provider switch saves its default when live control is available, including
after a retry. A successful resume owns
the controller at the host. If its tab closed while waiting, the session list
still exposes the local owner and its unload action.

For `/last`, Lua records the current and previous distinct session IDs per
workspace when `session_navigation` selects a foreground Harness tab.
`session_visits` reads the pair on first use and replaces the file under
`stdpath("state")/forge/session-visits/` when the pair changes. Temporary
callback scopes, previews and background placement do not count as visits.
The command focuses an open tab directly. For a closed destination it checks
the ID against the workspace catalog and uses the picker's resume path.
A change of selection or host invalidates a pending lookup. A missing ID
drops out of the pair without substituting a chat based on activity time.

Uppercase `S` in `/sessions` sends `session.active.terminate` for the highlighted
session. The host fences new input and child launches for that controller.
It terminates the selected provider binding and its managed children, then
collects their work through the exchange owner. The shared Forge host and
other sessions keep running. Native work interrupted by termination can have
an unknown outcome. Termination does not undo file changes.

The graceful `session.active.stop` and forced `session.active.terminate` paths
both suspend the queue, cancel owned checks, collect fork and startup work,
and release the lease before reporting success. A forced request can supersede
a pending graceful close. If collection fails, the controller retains its
lease and the picker can retry. A repeat after success returns the retired
epoch. Explicit resume creates a fresh controller from saved history.

The broker runs once per Neovim process, inside the shared Forge host. `client.lua` owns the JSONL connection to that host. Session-scoped requests and events carry a session ID, so sessions run concurrently and there is no globally active session. Listing and previewing saved sessions use shared host services instead. A preview names only the timeline to read and does not resolve a controller for either the caller or the highlighted session. On the Lua side, `session.lua` keeps each session's transcript buffer, composer, windows, and subscriptions in `harness_by_id`.

The interactive host resolves each root session to its own provider. It creates a shared runtime for each provider on first use and reuses that runtime for roots on the same provider. A saved session supplies its provider from storage. `/new` inherits the source session's provider, and forks and asides stay on their source provider. A provider fork is the only fork that changes provider: it starts a fresh native conversation for the destination provider, and the first prompt carries a one-time `<handoff>` of the source conversation. Harness checks the receiving chat's saved turns for acceptance. [Managed children](child-agents.md) reuse the handoff builder with a captured boundary. A child can start during parent execution because it reads only finished history, leaving the active exchange and the interactive switch's idle guard intact.

`/provider` opens a new chat or resumes a saved chat in the current tab. After
provider selection, the editor closes the picker and restores focus before
capturing the source selection and requesting its exchange list. A session
selection made while the request is pending invalidates the reply. An empty
list starts a new chat directly. Otherwise the editor opens
the destination picker, which offers **Fork to *provider*** first, then **New chat** and **Resume session…**. The activity and draft guard belongs to the source tab,
so work in other tabs can continue on their own sessions. Only the fork choice
requires an idle source tab, because a fork reads the source conversation. **New
chat** and **Resume session…** leave a busy source running in the background, and
the picker itself opens while the source works. The source view stays
in place while the destination provider opens. On success, the editor presents
the destination and saves its provider as the startup default. On failure, the
source view stays usable and the default stays as it was. `/sessions` resolves a
saved chat through the same host using the chat's stored provider, with the
startup default independent of that selection. The [timeline chapter](timeline.md)
describes how the destination replaces the source once it renders.

For a programmatic new chat, the editor sends any explicit provider, model ID,
and reasoning effort in `session.new`, not as a later `/model` command. The
host owns catalog validation and stores the selection on the new session
without changing the workspace's preferred model. The editor submits the
opening message only after the accepted session's composer renders.

`check_detail` reads the saved runs of other undeleted sessions in the same workspace, not only the current session's runs.

Each session has a `SessionCoordinator`. Provider work needs its `ExecutionPermit`, while control commands and input admission do not, so one session never waits behind another's provider work and a busy session can still accept input. The permit lasts from request preparation through execution finalization and is released before the final response or input update publishes readiness. A delayed input snapshot must not leave the editor busy after native work has settled. The exchange owner serializes mutation commands and retains their asynchronous jobs, so dropping a request waiter cannot abandon cleanup or publish a later result out of order. Transport admission reserves capacity for control requests during saturation.

The controller publishes its initial snapshot and opens native history while
it validates inherited model settings. A failed open can use workspace discovery.
If validation is still outstanding, first-prompt admission reads the catalog
before dispatch. The broker replaces unavailable inherited choices with concrete
catalog defaults and publishes the committed session snapshot. A newer explicit
edit wins over a late reply. Discovery that returns no concrete model produces
a diagnostic. Providers without discovery keep control of their selection.

`/new` and `:ForgeHarnessNew` open their tab before provider work finishes. `session_navigation.begin_new` binds the composer command set to that tab's composer at once, because creation can take seconds and keys typed there meanwhile would otherwise fall through to the user's own mappings; a submit before the session exists keeps the draft through `admit_composer_input`. The reply does not change the mode or focus of a composer the user is already in: `focus_state` leaves Insert mode only through the composer's entry guard when focus moves, and `/clear`, which keeps the focused composer, leaves Insert mode in `new_session` when it is submitted. A request the host refuses created no session, so `session_navigation.fail_pending` closes that tab with its buffers, mappings, and autocommands and reports the refusal in the view that issued the request. `/fork` and `/btw` open no tab until the host answers, because a refusal, such as a source with running children, would otherwise briefly draw a tab. `controller.fork_session` takes the command out of the composer with `composer_draft.take` and returns it on refusal; `session_navigation.open_fork` opens the accepted fork's tab under the child's id and focuses it only while the issuing view is still selected. `layout.rename_buffer` binds a placeholder-named view to its session without leaving the former name behind: Neovim keeps a renamed buffer's former name on a new unlisted buffer, which otherwise remained in `:ls!` for every `/new` and startup view. A tab whose session a switch is moving into another tab keeps the session's label until it closes, because `tabline` also resolves a tab by the transcript buffer a visible window in it shows. `:ForgeHarness` focuses its existing panes or opens them in a new tab. `/clear` replaces the session in the current Harness panes after creation succeeds. A fork first persists the child with its source session and selected native turn or checkpoint. The child shows its own timeline while it waits for native readiness. Provider preparation then runs outside the parent's lock, so a slow fork cannot stall the parent. A prompt sent early waits only on that child's fork gate. While the child reads `preparing`, `SessionPhase::preparing_fork` replaces its idle phase with `PreparingFork`, so the status split names the copy that the waiting prompt's `[submitting]` entry depends on; a retry that reopens a failed fork and the outcome of every attempt redraw that status through `HarnessBroker::provider_fork_status_events`, because they change only the session record and no exchange publication follows them. The host registers the gate before it opens the child and starts the fork task before it sends the response or `session_created`, so a failed delivery cannot leave the gate pending; the task holds its outcome event until that announcement finishes, which keeps the outcome after it. A `preparing` child with no gate belongs to a fork that a previous host quit or that failed before its task started, so resolving it records the fork as failed. The child starts with its own task, question, and agent state.

`/fork-at` lists the completed exchanges the transcript inherits, then the
chat's own finished exchanges. The writer resolves the selected exchange
against that same lineage inside the admission transaction. It verifies that
the addressed turn is the exchange's final completed turn. Native copies
preserve checkpoint IDs, so undo or deletion in an ancestor leaves a completed
copy usable. The picker and admission check compaction in the conversation
that supplies the copy. A provider handoff carries no native checkpoints.

`/fork` uses the newest completed local turn with a native checkpoint. Until an
ordinary fork has one, the writer follows its saved source turn back to the
owner. A second fork can therefore start while the first copy prepares or its
first turn runs. Both commands keep the issuing chat's settings and record the
session supplying the native conversation as the new child's parent. When the
selected turn belongs to an earlier ancestor, the lineage reader truncates
the parent's inherited exchanges at that turn before adding the child's own rows.

Each child starts with no exchanges of its own. Every fork and aside saves its
source turn in `fork.source_turn_id`: the selected turn for `/fork`, `/fork-at`,
and `/btw`, and the source's last finished turn for a provider fork, whose
`Ready` row has no native preparation. `fork_lineage::inherited_exchanges` walks
those turns up the fork chain using SQLite entity rows only (preserving source
exchanges rolled back after the fork via `exchange.rolled_back_at_ms`), and the
provider fork's `<handoff>`, saved transcript, preview, retention graph, and
session listing all read that lineage. The transcript and preview merge inherited
and local exchanges by original opening time. Inherited entries strip session-local
actions while keeping navigation links. The
native copy carries the provider conversation through the selected turn. After
native success the fork row clears its preparation and records that native
history was copied. Retention keeps every inherited ancestor exchange until the
fork is deleted.
When the original checkpoint is unavailable or an aside needs its immediate
origin, copying an unused native conversation requires an idle provider binding.
The writer reserves it while the adapter copies its head. A source without
local turns or inherited native history gives the child a fresh provider binding.

The native fork runs after preparation returns the writer, so a source can still start a turn between a `Current` decision and the provider's copy. The fork task then retries once against the checkpoint recorded in the child's fork point, which names the same history the child inherited. A fork that still fails leaves the child `failed`, and that state is not terminal: `SessionControllerRegistry::await_provider_fork` starts a new native attempt, under a new operation identity, for the next provider-bound request that finds the child `failed`, and concurrent requests share that attempt through the fork gate. A request that waited on an attempt reports that attempt's failure and leaves the retry to the next request.

A native fork of an idle source whose binding is not open yet opens that binding only as a fork source, and no owner reads its event stream until the source runs a turn. `ProviderBridge::retire_owner` drops a stream that no owner took before it waits for the stream's published events to be consumed; otherwise closing that session, and every close queued behind it, would wait forever.

Reconnect returns the current session and input snapshots with the owner's live publication epoch and sequence. The owner holds a bounded lease while the snapshot response enters the transport. Confirmation attaches that transport and releases the lease. The client can ignore queued notifications covered by the snapshot and follow later notifications under the same epoch.

### Aside sessions

`/btw <question>` answers a question about a session without interrupting it. It sends `session.fork` with `aside: true`. Admission records an Aside whose immediate history source is its origin. An ordinary fork of an Aside projects the same origin, and an Aside opened from another Aside uses its immediate source. On reopen the host resolves the origin's current name. `ProviderRequest::standing_sections` adds an `<aside>` section that names the origin and states the aside's role. The provider gets it once per binding and again after compaction. `session_tools_enabled` keeps the `harness_session_*` tools on regardless of `/config`, because inspecting the origin is the aside's purpose. `harness_session_exchange` reports an unfinished exchange's commentary so the aside can read a turn that is still running. The registry offers `origin_message`, the aside's only write to its origin.

`origin_message` delivers through `SessionMessageRouter`, which `BrokerRuntime` owns and `SessionControllerRegistry` binds, because a broker owns one session and cannot reach another session's controller. `SessionControllerRegistry::deliver_session_message` resolves the origin, waits for its own fork, attaches its publishers to the editor connection retained from the latest request, and submits the message as a `TurnKind::SessionMessage` that names the sending aside. The queue shows the turn's label, and the origin's model receives a `<session_message>` data element whose fixed instructions let it act on the message only where it agrees with the origin user's requests, so an aside's words never arrive with the origin user's authority. `CommandRequest::from_host_input` attaches the typed turn after the editor's own decoding, because `CommandRequest::from_input` never accepts one from an editor request. `queue` delivery, the default, waits behind the origin's running turn and queued input and never resumes a queue the user suspended; `steer` delivery carries the queue's control revision and enters the running turn as the user's own steering would. The registry releases the retained connection once shutdown has quiesced every request, so the outbound channel still closes with the editor.

The input journal saves an aside's typed message before the owner selects a
route. When the owner selects steering, the shared provider bridge claims
that same pending row for the running exchange. The claim matches the original
sender and content before adding the authored prompt reference and exchange
address. The live inbox updates the row in place after commit so Stop and
recovery see the same owner.

## Commands and operations

The Neovim composer parses Harness slash commands before it submits, queues, or
steers input. Lua opens editor views and sends structured operations for work
owned by the host. The host validates permissions, task transitions, and
execution against current session state. A Plan or Goal start carries its
request and attachment selections in the same operation that installs the
task and schedules its entry turn. Prompt RPCs carry user content.

`/debug` captures the source session ID, status and editor notices before the
composer clears them. A working status can omit the exchange ID, so
`debug_prompt` labels the last applied transcript block's exchange as a
display hint when available. The command needs no successful sync, prompt
capture or reconnect on the source. It uses the `/new` path with a first
prompt and the selected attachments. Only the new presentation can send that
prompt, after its first render. If opening fails or the new composer already
holds a draft, the original composer recovers the command while still free.
The new session's usual access and session history settings govern the agent.

`/report bug` and `/report feat` expand to report-specific instructions and
travel through the ordinary prompt flow. The provider-neutral `report_create`
tool is available to interactive root turns without a toolset toggle. Its invocation
scope resolves the destination from the same settings catalog root as
`harness_config` and waits for an explicit review of the submitted Markdown.
The approval reply and the exact draft belong to the same invocation. After
acceptance the host publishes a new file without replacing an existing report.

`session.active.input.apply` accepts a compact action that appends a compaction
entry to the live queue. The entry waits for the same delivery gates as a
queued follow-up. Reconnecting to the same owner sees the entry at its
current position. Queued compaction has no restart recovery record, including
entries queued by older clients as `/compact` text. History can retain that
spelling for composer recall.

`session.active.provider.usage.get` reads quota and native session consumption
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
The host reads committed turn totals in one history snapshot off the prompt
queue. Each turn belongs to its original session. The query follows managed
child links to include follow-ups and nested work. Input and output subtotals
carry independent missing-measurement flags.

`session.usage.breakdown.get` reads saved turn rows for the selected usage tab,
grouped by confirmed model or the managed session's saved profile. The cache
hit rate pairs input and cache reads on the same calls. The picker can show
those measurements in either view. With a live binding, the picker requests
native billing separately through `session.active.usage.billing.get`. An
unavailable provider read leaves retained measurements visible.

With indexed history, the session owner retains command order and progress in memory. The owner publishes progress for input or task mutations after their domain transaction commits. Recovery uses the prompt, task, and execution records committed by the relevant handler.

History readers order exchanges by their opening time and row ID. Native fork selection addresses the owning exchange and turn directly, so a later turn in the same exchange leaves the selected boundary intact.

When the owner retracts an exchange, it settles any outstanding native request and records the retraction on the exchange row in the same transaction as closure. Prompt references and late native receipt addresses remain available. Current history, fork selection, and native resume selection skip the retracted exchange.

A mutation that times out leaves the client unsure whether it ran, so retrying it blindly can apply it twice. `forge.command` prevents this by giving each mutation an immutable identity bound to the session, host epoch, method, and arguments. Rust records the response before delivering it, so a duplicate request returns the recorded response, and a client that lost an acknowledgement can ask `session.active.command.status.get`.

`session.active.command.apply` persists an operation ID before dispatch, and a compare-and-set claim lets each intent run once. `session.active.command.operation.get` can report an uncertain outcome but never replays it, and a restarted host never authorizes replay. A request rejected locally carries `not_admitted`, so the UI never reports an unknown outcome for a request that never left Neovim.

The live owner retains immutable request identities, FIFO order, and command progress. It uses that state to attach a duplicate waiter or return a completed result. The history writer commits command evidence before the owner exposes a new revision. Task and input transactions stage their command revision alongside domain changes and publish it after the commit succeeds. A replacement owner starts with an empty command queue. Its committed tasks, authored prompts, admitted turns, settings, and child operations supply the state the editor can recover.

The exchange driver and standalone provider operations hand prepared
lifecycle evidence to the history writer by value. The writer borrows the
record inside its transaction, and any dependent publication still waits
for the commit result.

The protocol removes command metadata before owner validation. For a fresh review, the captured editor selection takes precedence over caller hints. On retry, explicit caller fields take precedence over retained defaults so the owner can detect a conflicting selection. Resume and review admission reject unknown keys without retaining their contents.

Plan question retries compare the typed answer before attachment rendering. The store writes that original request alongside the committed result. A replay validates the saved operation, owner, source, set and revision, then returns the saved active elicitation in both the response and notification. This preserves legacy owner names and omitted fields without reapplying the decision.

For commands handled by the transport coordinator, the first response from the matching attempt shares its immutable outcome with the receipt. A repeated request gets a response with its own request ID and the same outcome. Status reads serialize the receipt with the original response ID.

Settings, permission, model, resource, compaction, and cancellation commands
enter the exchange owner's FIFO in admission order. A transition collects
conflicting execution and applies the latest intent. After a settings commit,
the owner queues a restart of the same exchange if it is still current and
parked. The exchange runtime retains the latest turn's typed input and
attachments until the next turn replaces them or the runtime closes. The
restart reuses that input with a `TurnRestarted` notice and the new settings.
Turn admission does not use workflow mode to decide whether to resume. A later
pause prevents an earlier change from restarting work. If the settings commit
but the provider does not accept the replacement, the command reports a
restart failure without treating the settings as rejected.

A settings change never changes a running child agent, and it stops children
and checks only when applying it replaces a provider process.
`ConfigurationCandidate::effect` maps each changed field to the provider
capabilities it alters and reads how each applies from the binding's
capability manifest, which every adapter declares (see
[Providers](providers.md)). Shell, approval mode, toolsets, timeouts, and check
policy are Harness-owned and alter no capability, so they commit as `Local`. A
write-scope change alone is `WriteScope`: Harness drains its own tool callbacks
and resumes the root. Any other change is `Settled` unless a changed capability
declares `Restart`:

- `Settled` configures the idle root binding. A running root turn is stopped
  and replayed with the new settings while children and checks keep running.
  If the root turn has children running, the command instead waits until the
  root turn ends (`AwaitingRootIdle`), because stopping a root that waits for
  its children would finalize it over an unsettled delegation tree.
- `Restart` collects the root turn, its children, and running checks before it
  configures the binding. Claude declares skill and MCP changes as `Restart`,
  because the CLI restarts to load them.

Harness filters skills by provider target and saved preferences before resolving
names. Each scope must have at most one enabled source per name. A workspace
source takes precedence over a global source. Only the winner grants file access
and enters the provider profile. The catalog retains both rows and shows their
effective state without writing back the override. The bridge carries override
warnings with the accepted open or configuration manifest. The broker reports
each source pair once per live session, ignoring child and retired bindings.

A command waits until the provider starts the turn it dispatched before it can
stop that turn (`DispatchStage`). Only output of that invocation counts as a
start: a replayed or continued turn inherits its exchange's earlier output, and
treating that as a start once let a second thinking change interrupt a replay
the provider had accepted but not begun.

Permission toggles compose with the preceding pending selection. Approval-mode
changes apply directly to bound callbacks and their pending mode-governed
requests. Proposal reviews and their own decisions keep their workflow authority.
An interrupted configuration attempt contributes no task progress. The resumed
attempt can contribute progress on normal completion, and the exchange spends
its allowance once at close.

`Admission::evaluate` reads an `AdmissionFacts` snapshot to decide which
commands, turns, tools, deliveries, and transitions can start. A task's input
delivery waits, rather than fails, while a stop still collects the work it
retired (`stop_collecting`) or a failed turn is still being collected:
admitted earlier, a task's input found the exchange it replaced still owing
collected results and failed before it was sent. A queued prompt does not wait
for a stop's collection, because a prompt sent after Stop starts while the
interrupt may still be outstanding. Execution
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

`forge.replica` keeps confirmed state, optimistic intents, and editor drafts apart. A reply removes only its matching intent and rebuilds the view over the newest confirmed state. Snapshots are scoped to their conversation, host generation, runtime epoch, and revision, so an older snapshot cannot replace newer state. A revision gap keeps the previous view until replacement state arrives. Failed state reads stay visible and retry after one, two, and four seconds (`controller.state_sync_retry_delays_ms`); a later successful read clears the failure and resets the sequence. A view keeps one `session.active.state.get` in flight per session and host generation, so an in-place session switch issues its own read, and a reply for a session the view no longer shows triggers a read of the current one. A `document_changed` patch does not discard an in-flight read, because the read's `timeline_revision` already orders it against the patch; a patch stamped with another runtime epoch or host generation is ignored.

A validated write-only change keeps the native binding. The owner commits an idle change directly. If a running root still has delegated work, the command queue retains the resolved patch, original operation and observers while releasing exclusive execution. Queue edits, steering, Stop, result delivery and approval-only decisions can proceed. The coordinator refuses new assignments for that exchange while existing work settles. Child activity or root settlement triggers reinspection ahead of later ordinary commands. A pending Stop gets priority.

The owner reacquires control and drains admitted tools before collecting a running root. The write-scope transition and Ctrl-I both wait for the old provider turn to settle. Independent checks continue. The owner publishes the committed policy before resuming the retained exchange with its captured input. If the replacement fails before accepting input, the command reports that the write scope changed and the interrupted turn failed to resume.

A restoring Stop that overtakes an earlier user submit retires the submit by command sequence and records its input receipt before it can enter the paused queue. Input reserved for that Stop and later submissions remain eligible. Stop can cancel deferred configuration or supersede replay. It leaves committed changes in effect.

An indexed restart pause retains the interrupted turn and its settled items while leaving the exchange open. The same transaction pauses elapsed timing and ends the collected invocation's waits. Already committed approval decisions remain available when the exchange reopens.

### Provider failure presentation

Harness keeps the [provider error](providers.md#failure-messages-and-recovery) intact until the owning session prepares a notice, command response or exchange failure. It preserves the outer host context and renders the provider error once, including any independent cleanup failures. Startup caches and publishes the same notice. Foreground execution uses the same explanation for the input rejection, failed submission and saved exchange failure.

The command outcome tells the editor what remains usable. A configuration rejection (`configuration_provider_rejected`) says the existing settings remain in effect. Failed reconciliation (`configuration_reconciliation_failed`) warns that execution is blocked pending recovery. Both include the provider's reason when available. The serialized rejection still carries just the provider kind.

Saved history displays the text committed with the failed exchange. If only typed facts remain, Harness uses the corresponding fallback without reading logs or `session_event`. The live message contributes nothing to completed-turn equality, serialized bytes or the digest used to recognize a late duplicate completion. Existing receipts and saved sessions require no migration.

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
Success reopens execution and lifts the collection fence. Failure closes execution for the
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
nothing to the owner that never held the document. Epochs are compared within one session.
When `/clear` reuses the panes for a different session, the old presentation stops updating the
panes but still sends its document close to the original session. Otherwise the host would
refuse to open that transcript again from `/sessions`. `session_navigation.activate` rebuilds a view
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
If shutdown collects its resources but still cannot commit, the retry notice
includes the latest transition failure.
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

`forge-harness-storage` owns versioned state directories, leases, SQLite admission and validation, preferences, and the pending message queue. Harness supplies the session records for each handle through `SessionHistory`. The storage writer publishes pending changes to the queue only after commit. During cleanup Harness checks and removes the workspace journals under the storage lease.

The same crate writes exchange openings, authored prompts, turn lifecycles, usage totals, messages, notices, and checkpoint references. It reads discussion threads against the live ownership decision supplied by Harness. When a replacement owner recovers detached work, Harness chooses the child-first settlement order and holds the session leases. Storage interrupts the remaining rows and prepares their summaries in that transaction. The retention graph follows surviving forks, prompts, task checkpoints, and artifacts before pruning unreachable rows.

Harness caches current exchange facts against the connection’s change counters. Storage reads those facts and the pending interaction in one snapshot. It records terminal requests with their original intent and verifies the result inside the transaction that writes the task transition. Harness publishes the resulting notice after commit.

Recaps read excerpts from the visible exchange summaries. Explicit session naming reads the last 16 visible root exchanges in chronological order, filling any remaining slots from inherited history. It includes the first 1,024 Unicode characters of each opening prompt or task title and each reply. It skips steering messages, images, attachments, commentary and operational records. Automatic naming reads just the first local prompt or task title. For Background sessions, storage reads the session metadata and Harness selects the model and compaction settings for the catalog.

During deletion, storage prunes unreachable rows and schedules an idle object sweep. Harness supplies the workflow’s checkpoint and report references, visits captured plan files, and removes submitted revisions under the session owner’s lock. Storage holds the idle version lease through both marking and deletion and yields to waiting state admission.

Harness supplies the display text and measurements saved alongside tool and compaction records. The storage modules `tool` and `compaction` call those functions on the exact observation they commit, including any merged native evidence. A saved view can read those facts directly from the owning rows.

History lives in `state/v116/state.sqlite3` at SQLite schema revision 120. The writer commits each exchange and turn under its durable ID and saves display facts with their owning entity records. It commits the collapsed summary with the exchange outcome at close. [Saved timeline hydration](timeline.md#saved-timeline-hydration)

Harness opens one read snapshot for each saved exchange request.
`forge_harness_storage::exchange::hydrate` reconstructs the exchange from
its opening, turns, source rows and terminal evidence in that snapshot.
Metadata requests skip message bodies. `exchange::read` records instruction
and skill reads against their original turns. Context inspection selects the
latest read for each source kind and path from the session's visible exchanges.

The resident session and exchange supply the previous state, addresses, and stream offsets for normal streaming, live projection, turn settlement, Stop, and ordinary close. The writer commits prepared keyed changes before the owner publishes them. Cold attach and detached settlement read owning rows. Saved display readers address local rows and their content ranges directly. A historical action that changes execution or history validates its authority through the owning workflow.

The live execution-state packet uses the session owner's settings, artifact list, and agent summaries. Startup and explicit state reads refresh those records. Agent lifecycle updates refresh the summaries while retaining the original agent identities.

Each session records its creation type. Conversation and Background start independently. Fork and Aside sessions name their immediate native source through their parent relationship. An inline discussion records the originating chat as its parent when there is one. A standalone discussion has no parent or `fork` row. A `fork` row holds the selected turn while native preparation is unresolved and records native readiness after the copy. Aside origin resolution follows ordinary fork links to the first Aside, then reads its parent's current name. An inline discussion clears aside context. Background context follows inherited history across those links.

The inline discussion admission transaction reserves the session and saves the source comparison, anchor, and opening input in `thread`. The host uses the originating chat's provider and copies native history from its latest usable committed checkpoint, so a subsequent running turn cannot move the starting point. Without a usable checkpoint, the discussion starts a fresh provider conversation. Standalone discussions use the configured provider and always start fresh. A failed native copy reports its error instead of starting fresh, and a retry addresses the same reservation. A discussion starts read-only, resumes with its own committed access instead of its parent's inherited policy, and accepts normal session permission changes. Confirmed discussion inputs remain in `pending_messages` until the same transaction admits their exchange or transfers them to the provider's steering claim. The session picker lists discussions with a confirmed opening.

A Subagent uses its immediate parent as its spawning session and opens its own timeline. Following only Subagent parent links finds the coordinating root, which can itself be a Fork or Aside. Retention keeps structural ancestors needed by surviving descendants.

Harness separates persistent settings from disposable execution state beneath `stdpath("data")/forge/harness/`. `storage::state::VERSION` selects `state/vN/` for history, captured objects, plans, checkpoints, traces, check artifacts, and private provider runtimes. A bump requires explicit user approval because the new host starts with fresh state and cannot open older sessions or plans. During pre-alpha, prefer a bump over a migration for a fundamental change to storage or recovery. Ignore retired preferences and display markers while retaining the surrounding work.

Writable startup upgrades revisions 118 and 119 in place under an exclusive lease.
After validating the input, Forge applies any missing agent columns and adds
five nullable fields to `exchange_summary` for net files, additions, deletions,
the edit object and its comparison with the checkpoint. Existing rows retain
unknown edit evidence. Schema and foreign key validation must succeed before
the transaction commits. A concurrent owner prevents migration. Read-only opens
require revision 120. All opens reject unsupported revisions and mismatched
schemas before restoring owners or admitting work.

The session encoder borrows the active session inside its versioned envelope.
Reads validate the format before decoding the owned session and checking its
task artifacts.

On the first turn of an unnamed chat the editor requests a title asynchronously.
It passes the exchange ID and the same Utility configuration used for commit
drafts. An explicit blank rename requests the recent outline instead. The document
service reads the addressed history and opens a temporary conversation without
tools. A typed name skips generation. The editor discards superseded replies.

The history writer accepts an automatic name only while the session remains
unnamed and the opening is still first. It stores the owning exchange ID under
`automatic_name_exchange_id` in session settings. Undo and retraction clear the
name only for that owner. Explicit renames remove the marker, so a manual name
survives even if it matches the generated text. The writer publishes
the committed name to the runtime owner before returning its lease. Opening
snapshots read this name from memory even when a separate rename request has
just changed it.

The broker observer forwards that committed name to the active root binding
when it first receives negotiated capabilities and after each name update.
It reads the published name while serializing delivery, so a delayed caller
cannot send a stale title after a newer one. Retracting the first prompt can
withdraw a pending title by sending an empty name. Native delivery never
changes the stored name or holds up the rename for a provider reply.

Recovery selects locally owned unfinished exchanges. A provider restart under
the same host can continue that owner's resident exchange. The session
compaction status uses the latest root compaction opening and that operation's
newest revision. An update to an earlier compaction leaves the latest operation
as the status owner.

The session owner holds the editor queue and an in-memory view of the provider
inputs it is still owed. An operation that produces input, such as a check
completion or question answer, commits the source and its `pending_messages`
row together. The writer publishes the row to the recipient after commit.
Live delivery routes from the prepared input and the exact source address.
Provider acceptance deletes the addressed row at its first committed acceptance
boundary. A rejected, failed, or interrupted attempt leaves the input available
until acceptance is known or the user cancels the pending send.

A replacement owner settles unfinished exchanges before it loads its pending
rows by recipient. The next eligible new exchange carries those inputs in
admission order. If a provider accepted a send just before the host died, the
replacement can offer it again because the host had not committed the deletion.
Live check results can still continue the resident exchange that requested them.
[Check collection and delivery](project-checks.md#exchange-completion)

The resident exchange applies usage reports under their original turn and
accounting position. Turn settlement, Stop, and exchange close write the
accepted reports and per-turn totals together. Historical usage views read
those totals. An addressed correction for a settled exchange reconstructs the
accounting from the saved reports and updates the affected turns and summary
in one transaction.

### Context growth

Each root turn saves `context_before`, `context_after`, and `context_compacted`,
so its growth is `context_after - context_before + context_compacted`. The
broker validates a thread report against its native binding before updating
the session meter. The foreground owner lends the running root turn to
`broker/ingest/thread.rs` only when the thread and current invocation agree.
A measured report updates the resident turn and the live heading together.
The exchange close transaction writes all three measurements and the summary.
Reopening a saved exchange reads those facts directly.

Every accepted root start advances the tracker, including turns that report
nothing. A silent turn breaks the chain of measurements. The heading needs
both endpoints, so a first measurement alone cannot display growth.

- **Before:** the preceding retained turn's `context_after`. It is absent when
  that turn measured nothing or when a compaction outside any turn ran after the
  turn started, because the earlier measurement no longer describes the context.
- **After:** the last measured request in the turn. A compaction the provider
  places in the turn clears it until the next measurement, so a turn that ends
  mid-compaction has no `context_after`.
- **Compacted:** a drop between consecutive measurements counts as removed
  tokens, never as negative growth. Across a compaction, the removal runs from the
  provider's pre-compaction count, or else the last measurement, to the first
  measurement afterward. An unknown starting count leaves it absent.

Codex's post-compaction `tokenUsage` carries zero input and output beside an
estimated total. The adapter marks it `estimated`, and the tracker skips it while
the context meter still shows it. The exchange summary takes its first started
turn's `context_before`, its last started turn's `context_after`, and the sum of
`context_compacted`, which is absent when any turn's is. Measurements never fall
back to an older reading, so growth analytics select rows where all three are
present.

The history schema stores ordered turn rows with native addresses and timing
under the exchange. Native start updates its admitted row and commits any
exchange phase change and adopted input in the same transaction. A start
replay checks the original timestamp in memory when its turn is resident.
After eviction, the broker checks the saved turn header. A matching start
timestamp has no effect and a changed timestamp fails. An unknown address
continues through turn admission. The native address resolves a single turn for a model
confirmation or diagnostic. That edit and its elapsed coordinate commit
together after the writer prefix. History reads validate the header's order
and owner before attaching its items, messages, and accounting.

An output-free retraction removes the exchange from the live transcript.
The session keeps the latest retracted exchange's settled turn in memory for
native collection. A late completion checks the turn's committed
outcome, timestamps, and the duration retained at settlement before storing
the first native receipt. The receipt records the merged duration. The
transcript stays retracted after collection.

A late receipt for a resident settled exchange updates its saved summary in
the same transaction as the turn. Usage applies the affected reports and
response timing to cached totals, and tool timing uses the changed intervals.
An addressed receipt for an evicted exchange may read its retained records.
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

The exchange row owns its opening and closing checkpoints. Finalization
records a close intent before checkpoint capture crosses the filesystem
boundary. A tool that remains active after its native turn ends keeps its
original address and can finish there without another provider turn. Live
elapsed refresh and collection-only clock changes stay in memory. Durable
lifecycle writes retain the observed timing needed to settle a detached owner.

`settings.db` owns global and workspace choices, provider tuning and selection, model pins, resource selections, logging preferences, and receipts that prevent replay of persistent mutations. Session overrides and settings-application snapshots live in the versioned history database. The settings store validates its exact schema. An unsupported record or corrupt canonical schema reports its cause.

For portable settings, imports, and resource toggles, `settings::receipt` retains the submitted method and typed parameters. It distinguishes an omitted choice from an explicit clear or default so a repeated operation ID cannot authorize a different edit. The store compares recognized request fields before checking the current revision. Unrecognized top-level parameters do not affect retry identity. When patching provider preferences, it preserves extension fields that the current host does not interpret.

Startup validates `layout.json` before opening providers or storage owners. A positively recognized retired layout stops startup with an error requiring `:ForgeHistoryClear`. Under the layout gate, the command checks old leases, database owners, and repository process evidence before moving or deleting files. It keeps a compatible `settings.db` and permission rules at their existing paths. It moves incompatible settings databases and their SQLite sidecars, old provider selection, logging files, and legacy JSON subagent profiles to `retired-settings/` for manual recovery. Archive conflicts stop cleanup before any setting file moves. The interrupted-reset record lives outside the root and persists until cleanup publishes the canonical layout. Missing markers alone do not authorize deletion. Root aliases remain invalid, and cleanup removes generated junctions without entering their targets.

The reset leaves `reset-notice.txt` at the root because the editor that ran the command has stopped its host and discards the command's standard error on success. `storage::layout::take_reset_notice` removes the notice under the layout gate, and `SessionRuntime::initialize` returns its text as `storage_notice` after registering the next Harness session. Services-only initialization leaves the notice pending. A host that stops between reading and removing the file leaves it for the next start, and a failed take is logged without failing startup.

`storage::state` owns ordinary version cleanup. State users retain `locks/vN.lock` through their final dependent operation; cleanup also checks retired `state-locks/vN.lock` files. `:ForgeHistoryClear` collects its editor's host and attempts every version, preserving an entire version whenever ownership or repository process collection remains unresolved. It preserves canonical settings and shared repository lock files, reports individual failures, and can remove stale versions while another version remains live. Filesystem deletion failures can leave a partial version and remain visible.

History uses SQLite WAL mode with FULL synchronization. A configuration
transaction captures its preference update with the session's recovery intent.
Completion applies that preference in the persistent store and acknowledges the
intent. A persistent receipt makes that preference update idempotent if the
process exits between the commits. Mutating transactions take write admission
before reading baselines, while history readers retain snapshots without
blocking commits.

The input queue belongs to the live session owner. Its journal reads the
session's inline discussion reservation once at open. Submitting and editing
prompts reuse that decision without querying the thread table. Authored prompts, admitted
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

`broker/execution/active.rs` owns the foreground exchange through settlement.
Callers can inspect the record, perform a named operation or transfer ownership
to the waiting slot. `forge-exchange/src/active.rs` checks the invocation and thread
before lending the running turn to context accounting.

Root and child owners route native facts through `broker/ingest/`.
An `ExchangeEdit` validates the invocation and prepares one change.
The storage operation for that change runs before publication. If it rejects
a write, the edit restores the affected record. The owner then handles its
own effects, such as root steering or child task activity. Publication checks
the projected predecessor and rebuilds from the resident owner on a mismatch.

Copilot todo updates refresh the live root status. They have no exchange
record, tool relationship or saved history.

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

The resident exchange and timeline own tool output and unfinished assistant
text. They apply updates by the original turn and item address. Session
release discards raw output, including bytes received from a background tool
after its turn settles. Durable tool records hold identity, lifecycle and
outcome, final arguments, and structured changes. Message completion saves
the full body.

`HistoryWriter` (`forge-harness-storage/src/writer.rs`) owns one write thread per state root. It
runs queued commands in separate savepoints inside one transaction and commits
the batch with one disk sync. Owners wait for a commit before publishing the
durable transition. A confirmed rollback leaves that scope available for
retry. If the commit result is uncertain, the writer fences the affected
session until recovery and keeps serving other scopes. WAL readers keep their
own snapshots.


History owners can borrow the writer's store through `HistoryWriter::lease`. The writer hands the store to the calling thread in queue order and waits until the lease returns. The question controller takes a lease per operation. `HistoryWriter::lease_for` serves one-off writes. A lease stays on its thread and cannot cross an `await`. A thread holds at most one, so session deletion keeps its own connection when it runs another owner inside its transaction. `HistoryWriter::commit` joins the next batch and returns after that batch commits. `HistoryReader::current` (`forge-harness-storage/src/reader.rs`) lends a standing read-only handle from the root's pool, which closes with the last writer handle. Other direct opens include the broker's session-long store, Background preparation, session deletion, and history clearing.

The reducer step runs off the runtime workers. `ForegroundRuntime::apply_update`, `finish_foreground`, and the reconnect capture take the broker with `lock_owned` and run inside `spawn_blocking`, so the step's remaining synchronous commits and its projection work never hold a worker that the transport and other sessions queue behind. `off_worker` gives the same protection to a lease or an awaited commit taken on a multi-thread runtime worker.

Each live session owner holds an operating-system file lock for the controller's lifetime. The operating system releases the lock when the process exits, so recovery needs no heartbeat. Owner-checked saves stop a stale broker from overwriting its replacement. A lock collision names the saved session in a structured error. The Harness open flow reads that session's committed transcript and installs it in the requesting tab after the read succeeds. Retrying uses the same session ID, and a successful acquisition installs live panes only if the destination still belongs to the request. Deleting a session takes the lock and commits an intent before filesystem cleanup, and interrupted cleanup resumes at startup.

Sessions and preferences decode at their current format versions. The version directory excludes incompatible history before domain decoding. Completed bodies live on their owning rows. Observer connections are read-only, so explicit history inspection and rollback previews can run during a provider turn.

## Input delivery

Antigravity can return a normal terminal reply immediately after refusing a tool.
The session execution owner tracks the last unanswered denial per invocation.
For foreground work, Harness sends one ContinueRequest with the decision in a
PermissionDenied notice. This uses the existing settlement ticket and a fresh
submission in the same exchange. A later reply, new work, Stop, or an abnormal
terminal outcome prevents this continuation. A second denial cannot loop.
The continuation consumes no network retry attempts and carries no original
prompt, attachments or already delivered queue entries.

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

For task work, a turn records that its exchange asked a required question without
reserving another input. If the exchange closes, the task records at most one
successor for that close. Required answers and their delivery still gate admission.
If the answer resumes the original exchange instead, it stays part of that
exchange and does not reserve a second task input.

Editor prompts capture an absolute source path and the selected text or cursor
line before collecting the request. They pin an existing active session at
invocation. If a submission needs a session, commands confirmed while creation
is pending share its reply. The host creates the session in its workspace and
Lua binds that session to retained buffers without opening a tab. Both commands
enter the same automatic user input path as the composer, so the owner controls
steering, queuing, and transcript publication.

The global `A` launcher captures the editor excerpt before navigating to the
active session. It appends a linked fence for whole lines from workspace files
and starts Insert mode on a new line below the fence. Other excerpts share the
timeline's blockquote append path. Neither path submits or changes attached
paths. Buffer-local view mappings take precedence.

`selection_menu.lua` observes mouse drags and opens a nonfocusable float after
Neovim finishes the selection. It tracks button clicks by screen position and
checks the source window, Visual endpoints and destination session again before
dispatch. Quote shares the editor and transcript `A` handlers. Explain builds
an independent aside draft from the same editor excerpt or transcript source
rows and calls `controller.fork_session` without taking the composer draft.

Harness `@` completion walks the prompt's workspace once per Blink completion
context. The source runs `fd` or `fdfind` asynchronously and reads NUL-separated
paths through a stdout pipe. It gathers hidden paths and empty directories and
prunes configured directory names. A new query scores literal path characters
with the Snacks fuzzy matcher in scheduled slices. Extending a query can reuse
its previous full match set. Only the current request publishes items, up to
Blink's menu limit. Blink handles insertion and label rendering in source order.

Leading `../` segments switch completion to directory browsing. The source
ascends from the prompt's workspace, then resolves any directory components
before the last slash. An asynchronous directory scan supplies only direct
children, so `@../` does not walk an entire parent tree. The source reuses the
snapshot while edits stay in the same directory and preserves the typed path
prefix in each completion.

The session owner holds the user queue in `SessionInputQueue`, and
`session.input.*` works without the provider execution lock. Ctrl-S submits
an automatic prompt, which steers a running turn when the provider admits
steering. Ctrl-Q queues a follow-up. Each group keeps FIFO order. A live
owner publishes queue state on reconnect. A new owner loads owed messages by
recipient, and the composer can recall saved authored prompts.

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
capture the draft and send one `session.active.input.apply` with the text and typed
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

A positively accepted steer belongs to its admitted turn and exchange. The
history writer retains its original authored prompt and removes its exact
pending row with the acceptance. The first native consumption echo can update
the saved display timestamp. A live editor reconnect retains its owner's
awaiting-consumption state. [Adapter consumption evidence](../provider-submissions.md#acceptance-and-consumption)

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

Ctrl-I identifies pending user steers from the live exchange, input queue, and
command intake. The owner selects the root invocation active when collection
starts and applies available consumption reports before interrupting it. If the
selected steers have all been consumed, the command does nothing. The interrupt
can run while the session-control semaphore is held.

After collection, the owner settles in-flight steering deliveries before it
continues the selected exchange. The history
transaction adopts unsent steers and removes their queue entries together.
Unread steers in the selected exchange keep their rows. The replacement carries
those steers in order and skips any that the old turn echoed during collection.
Uncertain collection blocks the handoff, and Ctrl-C can supersede it.

The transfer validates the selected queue entries and prepares their new
exchange rows before retiring unused send attempts. It stages those rows and
queue removals in place. If the history transaction fails, it restores the
removed queue entries at their prior positions and removes only the staged
exchange rows and their index entries.

In `forge-exchange`, `SourceSequence` orders the `ExchangeNode` records for turn content, delegations, clarifications, steering, plan resolution, and artifact changes. Timeline events carry their original session or exchange owner. An exchange anchor counts stored nodes and excludes projected events and questions.

The shared session execution engine owns each admitted invocation and retains native submission and collection independently of foreground result waiters. The shared native runner retains terminal evidence and completes provider collection before the authoritative `Turn.Completed` event. Harness then applies its host commit ticket. An RPC acceptance, a message completion, or an interruption acknowledgement cannot replace that event. A native command can have a longer lifetime than the foreground invocation that started it.

The turn row commits a digest of the collected receipt alongside its native completion time. An evicted receipt can be verified by turn ID without loading the original transcript, and changed usage or input coverage fails verification. The first late native receipt updates the owning exchange's saved collapsed measurements in the same transaction as its accounting and boundary.

The first provider compaction observation for a live exchange appends one source node against that exchange's current durable tail. Later observations edit the same node. The broker updates the live owner and publishes the row after the transaction commits. A validated terminal receipt includes running compactions on the same native thread in the completing exchange. When the provider cannot compact in the background, the terminal transaction records those compactions as unconfirmed alongside the turn, accounting, messages, and tools. A rejected receipt leaves every row intact. Providers that support background compaction continue to report the operation independently. Compactions owned by other exchanges or other threads keep their own lifecycle. Indexed history resolves a late first observation through its admitted native turn and appends it to that exchange's source. A subsequent observation revises the original compaction row while preserving the exchange and turn completion. After owner loss, recovery settles running compactions of unfinished exchanges in the same transaction as their detached turns. The compaction's completion time reflects its last retained observation.

The adapter marks a known running command with `ToolItemEvent::Backgrounded` before reporting normal foreground completion. `ToolStore` persists that lifetime on the original invocation and keeps the command running until its native completion arrives. Unmarked unfinished tools still settle as interrupted when the foreground turn ends. A turn ending in cancellation, interruption, or failure settles its running tools even when they were marked as background work, and a later completion cannot reopen a terminal result.

`thread_open` returns the binding's sole ordered observation stream atomically with its identity and effective capabilities. That stream also carries background-command output and provider-initiated compaction after foreground settlement. The binding registry resolves normalized thread, turn, and item identities to their original execution owner before forwarding them. The session collector queues events without waiting for the broker lock, so foreground work cannot block intake; the active broker drains invocation events before session events so lifetime admission precedes late completion. Delivery resolves the original stored tool and permits completion only while that exact background execution is still running. Output chunks are queued for the history writer when they are published, historical updates preserve the current foreground view, and a failed subscription is reported rather than treated as an empty stream.

Managed children consume that same session-event contract alongside their invocation stream. `AgentRuntime` consumes identity observations and open results from the same retained owner, continues forwarding during shutdown, and drains final events before reporting child completion. No active-session identity polling roundtrip runs alongside that owner. Every forwarded invocation must belong to the current child and task; a foreign observation fails the task without bypassing cleanup. This ordering prevents a stopped child command from remaining marked as running after its child has completed.

A correlated `Turn.Error` received after collection appends diagnostic history to its original turn row. Harness deduplicates the diagnostic by that turn's saved observations and commits it with the corresponding timeline notice. The terminal outcome and retry decision stay on the same turn row, and the binding stays available.

A completed turn whose actual model remains unknown can accept its first positively correlated `ModelResolved` observation. That refinement belongs only to the original turn and survives reload; it does not confirm a successor's model or replace configured defaults. A completed turn with a known actual model rejects a conflicting late change.

The winbar displays `Session.resolved_model` when the provider has reported one and the configured model otherwise, because the user's selection is the model the provider runs. It names that model by its catalog label, and until the catalog loads it uses `Session.model_label`, the label recorded when the model was selected and kept in the provider preference's `ModelSetting.label`. An ACP catalog appears only after a binding opens, so without the saved label a new session would show the raw alias `opus` instead of "Opus 5.5". The label is presentation only: `HarnessSession::select_model` replaces it with every model change, and configuration with a catalog refreshes it because an alias can later name a newer model. A provider-reported model takes precedence only because it can name what an alias such as `default` selected, or a substitution the provider made. A started turn has no model evidence until its own `ModelResolved` arrives, so the broker keeps the previous resolved model when a turn starts and replaces it only with the new turn's resolved model; configuration that selects a different model clears it.

The winbar's thinking and speed values, and its waiting `*`, come from the editor, because the session snapshot carries only applied settings. `selected_settings` in `views/harness/controller.lua` layers the changes the host has not applied over the applied session: first each `session.active.configure` request in the order sent, then each unsettled queued input that carries `config`, which applies at its hand-off. A model change without a thinking level takes the model's catalog default, as `HarnessBroker::build_configuration_candidate` does. A request records whether it waits: one sent while a turn runs or hands off (`activity.turn_pending`) is answered only after the stopped turn restarts on the change, and every request sent after a waiting one waits behind it. A request sent while idle does not wait, although the host takes a second or two to answer it, because `SettingsRun` fetches the provider's model list to validate the change and the owner's activity reads `working` meanwhile; the winbar shows its value at once, so a second effort key press also steps from it. The marker shows while a waiting change or queued `config` is pending and a selected value differs from the applied one. A request leaves the list when the host answers, applied or rejected, and a request from another session or an earlier host generation never counts. The thinking value names the level the provider runs: `default` sends no level (`ReasoningSelection::Default`), so `model_options.thinking` resolves it to the catalog's `default_reasoning` when that is one of the model's levels and keeps `default` otherwise, and the model picker offers and preselects the same value through `model_options.reasoning_choices`. Before this rule the picker preselected the first listed level, which no provider had been asked to use.

`session.active.turn.cancel` and explicit task pause commit through the exchange owner.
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
- **Interrupt deadline.** The abandonment, the interrupt, and the release
  share `STOP_INTERRUPT_DEADLINE`, twenty seconds, the longest settlement grace
  any adapter allows. After `STOP_INTERRUPT_WARNING`, five seconds, the
  collection publishes the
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
it. `interrupt_timeout_warns_then_restarts_while_status_tracks_new_input` in
`forge-harness-service/tests/service/owners/stop.rs` holds the mock provider's interrupt for the
whole deadline and requires exactly that sequence of statuses, the warning,
the timeout error, and the restart, in that order.

When the exchange's check and delegation obligations settle, Stop records an
interruption on the original turn and closes the exchange as `Cancelled` in the
same transaction. A matching native result that arrives after acknowledgement
can add its provider boundary to the original turn while preserving the
committed terminal outcome.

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

An execution control fingerprints the execution record it decided on without the scan-owned `progress` (`control_fence_digest` in `broker/plan_execution.rs`), because the foreground rescans progress every five seconds: a `plan_complete` request that waited for its turn to end was otherwise refused as "execution control changed before commit", which failed the turn and paused the task. The commit keeps the stored progress unless the control computed progress of its own. Collection also stops plan-execution progress scans. A scan is ordinary foreground work, and a collecting command keeps the effect gate closed until it ends, so a scan requested after collection began stayed staged while finalization waited for its result; Ctrl-C with a pending approval then waited for the 30-second collection deadline. `ForegroundTransaction::next` therefore yields no `PlanScan` while `collection` is set, and the step ignores a tick that was already selected. A plan question staged by a finalizing planning turn is settlement work, like a plan submission, so `ForegroundJob::disposition` classifies it as `Settlement` so it runs behind a closed effect gate instead of waiting out the command's deadline. When the reducer settles a turn while an observation or scan read during the settlement commit has started work, the driver drops effects that never started and joins the running ones, publishing any output they forward, before it reports the turn finished.

Failure finalization settles every turn still `Running` as the exchange outcome after native cleanup joins (`Exchange::settle_running_turns`), because a terminal event that cleanup dropped will not arrive later; without that step the failure checkpoint rejected the exchange and left it finalizing. A Codex interrupt registered before `turn/start` is acknowledged waits for the acknowledgment, then interrupts the acknowledged turn.

Typed provider cancellation enters the same collection path for root and managed-child requests. A native interruption remains `TurnOutcome::Interrupted` after a settings change; finishing host cleanup cannot turn it into normal completion. `Completed { stop_reason: Normal }` alone permits automatic continuation. Token limits, request limits, and refusals retain their exact stop reason and stop automatic retry or task/agent continuation until the user authorizes more work. It stops retries and cancels unsent child submissions while retaining evidence for uncertain or accepted sends. Provider error text does not determine cancellation, and a child cleanup failure remains a failure that requires collection.

A failed child shutdown triggers one more collection attempt within the original deadline. A joined driver can report an earlier observation error on its first close. A successful second collection releases the agent slot while preserving the failed task. If the adapter or execution registry still cannot confirm shutdown, Harness retains the slot and blocks checks. The session log records the first observation failure in `provider.observation_failed`, the initial shutdown error in `agent.cleanup_failed`, and the outcome in `agent.cleanup_retry`.

Changing workflow mode interrupts the provider and pauses the exchange, which keeps its request, plan, goal, and initial checkpoint. Task controls that pause, clear, resume, or change a plan's review collect running work through the same parking; a new task does not (see [Task changes during a turn](#task-changes-during-a-turn)). Collection cancels the parked exchange's checks, and their results, whether a run ended cancelled or finished before its cancellation landed, can no longer reach that exchange. The admission that supersedes it therefore retires those owed results as Stop does (`HarnessBroker::retire_superseded_check_results`) before the guard that keeps a new exchange from bypassing an undelivered check result; that guard once failed the next task's input within a millisecond, paused the task, and failed the parked exchange. Children, steers, and checks still running without a cancellation request keep their claim. The next admission closes a parked exchange, so a control that leaves no current task, such as Clear, closes it before releasing control. Collection whose provider turn already completed instead leaves the exchange finalizing, with its final checkpoint deferred to that next admission. When the control leaves no current task, the task command therefore runs a follow-up cancellation settlement (`TaskStage::SettlingFinalization`) that closes the exchange before the control reports completion. A configuration change or task control that fails after its collection parked the exchange schedules no continuation. Its failure path records the command in `ExchangeDriver::failed_parking_command`, and once no turn, queued turn, command, or retained stop remains, `ExchangeDriver::failed_parking_release` has `HarnessBroker::owner_fail_parked_exchange` close the exchange as failed, stating that the change that stopped the turn failed, with the cause of the task's own turn when it failed before its send. A task input whose turn fails before its handoff began (`TurnDispatch::NotStarted`) reaches the command as `OperationFailure::DispatchRefused` with that turn's error, and the command reports `TaskSynchronizationFailure::DispatchRefused` instead of saying the provider did not confirm the input; the task still pauses, because re-admitting the input would repeat a failure the host cannot explain. `fail_foreground_dispatch` records `foreground.admission.failed` in the session log and puts the error text in the host log beside it. A closed exchange that never started a provider turn is cancelled rather than reported as completed work. A parked continuation in which the model produced nothing, such as one `/goal pause` stopped before its provider answered, is deleted rather than closed: `Exchange::is_output_free_continuation` admits only an `ExchangeOpening::TaskContinuation` with no nodes, tool calls, check runs, or host edits, and `HarnessBroker::close_parked_exchange` removes it, so the next prompt draws no continuation notice above an empty `Thought 0s` heading. An exchange that a user prompt or a task start (`/goal …`, `/plan …`) opened always stays, with its start row.

A closing checkpoint failure leaves no workspace comparison but does not
block admission if the exchange itself can be saved. Unsettled native or child
work and a history write failure can still prevent closure. Stop cancels
queued child assignments before their execution slots are released. A later
exchange can assign new work to those child conversations. Normal completion
waits while children run, cancellation collects them through its control
transition, and failure settlement interrupts the failed exchange's children
and services their completions.

On attach, the replacement host acquires session and child leases and settles unfinished work under its original exchange IDs, children first. Finished turns keep their outcomes and native boundaries. A recorded Stop keeps the cancellation cause. An existing close intent keeps its outcome. Remaining work closes as interrupted, and the owner pauses the task. Recovery uses recorded timing and excludes the interval when no host owned the exchange.

The replacement host keeps committed checkpoints. An exchange whose owner exited before it committed a closing checkpoint has no workspace comparison. A workspace rollback reports the missing checkpoint if its range includes that exchange. The next prompt or task resume opens a fresh exchange. When the host exits, Lua shows a reconnect error over the retained transcript, and reopening Harness reconnects.

## Tasks and recovery

`Task` owns a private `TaskLifecycle`: Active, Suspended, or Finished. `WorkflowState` contains a planning, execution, or goal state, and each workflow defines its own phase enum. Plan has Draft and Review, Execute has Implement, Check, Resolve, and Verify, and Goal has only Work. Suspension preserves that phase, and read requests never settle tasks or clear waits.

The controller validates candidate updates before replacing the task and committing its dependent artifacts. Artifact snapshots remain available for the plan, timeline, and transport adapters, but consumers cannot obtain a mutable borrow of the live task. Loading a task also validates its workflow against the serialized phase and lifecycle summary.

Under the session mutation gate, `commit_task_effects_locked` validates the
fence and applies the caller's change to a copy of the active task. It keeps
the caller's return value while `commit_event_task_effects` persists and
publishes the task and its effects against the same runtime snapshot. A
replayed exchange close returns no new value.

Gate phases contain an `ExecutionContract` whose private construction requires an accepted revision and a workspace baseline. Verify additionally requires accepted manual actions and passing automated evidence for that revision. `SuspensionReason` distinguishes user pause, no progress, total exchange exhaustion, provider limits, and reported failures while retaining the workflow variant.

Goal completion and blocking tools acknowledge a pending request in the invocation's retained host-effect batch. They do not change the task during live publication. A normally finished request stays on the current task until exchange close. A stopped or failed exchange cannot complete or block the task from that request. The close transaction records the result once.

### Task changes during a turn

A task start, attachment, fork, or replan (`/goal …`, `/plan …`) that arrives
while a root turn runs commits at once and leaves that turn running. The
command skips collection: no interrupt, no parked exchange, and no tool
admission closed for the running turn. `TaskCommandRun` commits the task with
its entry `Pending` and answers `TaskCommandOutcome::Scheduled`. When the
running exchange closes, the owner's task boundary admits the pending entry as
the next turn (`task_input::pending`), so the new task starts under its own
turn envelope: prompt mode, approval mode, tools, executor model, and
compaction are fixed at turn start, and the entry admission applies the
task's. No state records "envelope pending"; a pending entry is that record.
If the running turn ends before the command commits, the ordinary delivery
path runs instead.

A goal that replaces chat or another goal shares the running turn's envelope,
so the command also steers a Harness notice into that turn
(`TaskCommandProgress::SteerInput`, installed by
`ExchangeDriver::steer_task_notice` in the ordinary steering lane). The notice
carries a fresh input identity: its acceptance acknowledges nothing, and a
notice that is refused, abandoned, or never read pauses nothing, because the
entry still runs as the next turn. The model can therefore read the goal twice,
which costs less than a turn that never reads it. A plan or an implementation
needs a different envelope, so it gets no notice.

The running turn may still call tools of the task it started with. A control
call admitted after the replacement fails its task-scope check, and the
executor answers it with an ordinary tool refusal naming the new task
(`tools::invocation::TaskReplaced`) instead of a bare stale-task error. A call
already running when the task changed loses its authority when it commits. Turn finalization drops goal and execution evidence
whose permit no longer names the current task, and a later turn of the same
exchange, such as a check result's, runs without the replaced task's permit.
Pause, clear, resume, plan review changes, rollback, Stop, and configuration
changes keep collecting the running turn.

Control mutations require the exact `TaskPermit` revision. Turn progress uses a separate observation fence that survives legal phase handoffs and changes on user control or explicit recovery. This lets turns contribute to the exchange across phase changes while preventing late callbacks from affecting a resumed task. `TaskTurnId` deduplicates observations, and terminal outcomes retain the stable task identity.

`TaskNextAction` derives provider work, local checks, or a wait from the current lifecycle and phase. Durable continuations use a `TaskWork` enum: Provider carries an instruction, and Checks carries no synthetic prompt. A continuation identifies its exact completed source exchange, so a newer chat exchange cannot strand it. Resuming Check reserves local work instead of starting a provider turn.

Workflow changes never enable writing or widen filesystem scope. When an access change restarts and resumes work, Harness tells the model the previous and current approval modes and asks it to inspect interrupted operations before retrying.

Plan acceptance without an approval mode stops for review questions: the host
stores the frozen execution request on the plan review, leaves the plan
`AwaitingReview`, and publishes a `question` event with owner `plan_review`
from the commit that stored them, so an editor that holds no snapshot learns of
the wait at once. While those questions have pending decisions the status
projects `AwaitingInput` with the plan as owner. `/task resume` in that state
fails with `task_awaiting_answer` and the waiting question set id in
`error.data.question_set`; the failure leaves `TaskChange::Resume` unchanged
for paused, blocked, and failed tasks. The editor opens the pending question
for that code instead of reporting an error. The editor decides question
presentation in one idempotent `reconcile_question_presentation`, called from
each question, status, and activity change and from `WinEnter`, `BufEnter`,
and `TabEnter` of the transcript and composer windows. Only a successful open
marks the question presented, so a deferral for a missing window, typing, or a
busy session retries at the next call.

Restart recovery keeps committed phases and completion evidence. Explicit
resume reactivates the retained task and uses its saved typed entry or
continuation. Recovery revalidates the task revision against the admitted
turn's input identity. A live delivery failure reports its original provider
cause and leaves continuation authority with the task owner.

New conversations start in Ask; current conversations retain their explicit approval mode, including across Plan â†’ Execute. The plan-review answer to "How should execution handle tool approval?" is such an explicit choice. Entry admission commits it to the session through the same permission authority as `/allow` and publishes the configuration, so Implement continuations, Verify, and resumed phases run under it, the winbar shows it, and a later `/ask` replaces it. Only the executor model stays a per-invocation `TaskInvocationConfiguration` override. When approval was also an override of the entry turn alone, continuations reverted to the pre-acceptance mode and raised review popups the user had already declined. Database replacement discards obsolete task state rather than reconstructing it. The current task decoder validates phase payloads instead of guessing transitions from an older representation.

After exclusive runtime ownership is acquired, recovery also settles detached background tools inside already-completed exchanges. It preserves the foreground outcome, output, and last observed duration. On a fresh Copilot binding, native history is checked for unmatched tool calls; only a verified incomplete suffix can be truncated, and the retained prefix is checked again before new input is sent. Copilot never records a completion for a call that an abort interrupted, such as an interrupted shell command, although the abort closes that call's turn and the conversation continues after it. Such a call is settled history rather than a suffix: counting it once rejected every later resume of the session, because the conversation after it could not be truncated. The repaired session's provider prompt cautions that prior actions may have completed and must be inspected before repeating writes. Successful recovery does not emit an editor warning; ambiguous history blocks admission rather than discarding completed work.

## Plan generation

The broker owns plan generation as one bounded continuation loop for every backend. Each turn can apply plan edits to the canonical document or submit the plan. An eligible exchange that closes without a submission can reserve another exchange. Every question a planning turn asks is required: `question_ask` waits for its answers in Plan mode whatever its `wait` argument, and the tool watchdog gives that wait no deadline. An asynchronous question let the planner end its turn with the question unanswered, and successor exchanges with nothing to plan from then ran the loop into its no-progress limit. A required question stops execution while preserving the continuation, and the stop does not count as a failed progress attempt, even when the user answers before the turn finishes settling. A typed prompt after the loop has stopped at a limit runs as a conversation turn, so the model reads it, and `/plan retry` resumes planning with it in the conversation. A prompt that admission refuses, such as a typed answer while a question needs its explicit source, raises `PromptRefused` from `normalize_foreground_interaction`; `admit_prepared_foreground` answers it as a rejected command with the `prompt_refused` code, so no turn starts, fails, or restarts the provider, and `InputExecutionResult::Refused` leaves the queue entry failed with the refusal's reason instead of `Provider did not confirm message acceptance`. The refusal does not pause the task. An interrupt or host stop ends a waiting question with its turn, because the provider keeps no pending tool call across either; `HarnessBroker::retire_stopped_questions` retires it and adds a `Question lost` transcript row that names the question and says to type the answer and run `/task resume`. It adds the row only for a question whose task is still current: a control that clears the task, such as `/plan cancel`, ends the question with the task, and advice to resume would name a task that no longer exists. `ContinuationBudget` uses a default total allowance of 20 exchanges and stops after five consecutive exchanges without observable progress. Plan acceptance carries consumed allowance into Execute; review revisions do not replenish the total allowance. Explicit resume or retry resets the continuation allowance while retaining task history.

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

The session owner keeps the latest `ContextUsage` measurement in memory and publishes it to the observer. A replacement owner waits for a provider measurement of its own. `AutoCompaction` is a per-session policy with an enabled flag and a token threshold. It is off for ordinary sessions, and Background sessions enable it at 128,000 tokens. It runs after completed provider work. The threshold uses `ContextUsage.used`, the latest request's measured window occupancy. A tool-using turn can report more total input than the context holds without reaching that threshold. `AutoCompaction::validate` rejects a threshold at or above the reported capacity. `compaction_threshold.lua` offers presets below that capacity.
The `/context` request reads outside prompt admission. The coordinator takes a
published window measurement from the observer and reads instruction and skill
evidence in a history snapshot. It releases the history handle before querying
the exact live provider binding. MCP expansion
carries that binding and the applied resource revision. A reply from a retired
binding or superseded selection cannot add catalog details to the open panel.


Indexed automatic compaction seeks the newest started turn in the latest local
exchange. It checks current compaction metadata in that exchange and records
the once-per-turn decision before dispatch. Selection leaves transcript content
and compaction summaries in their streams.

When an interrupt carries steers into another turn, the broker commits the
transfer on the execution record and publishes only the adopted input rows.
The timeline cannot overwrite the opening checkpoint. If the transfer write
fails, the broker reports the error and drops the selected steers. A turn that
fails to start does not recreate them as drafts. Stop discards waiting user
follow-ups and unsent steers while keeping provider acceptance evidence.
When Stop overtakes an unclaimed opening prompt, the owner records its
recoverable draft before clearing follow-ups. The idle cleanup path applies
only when no opening prompt needs that recovery.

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

Codex runs `thread/compact/start` as an ordinary turn on the compacted thread. While its normalizer is bound to the compaction's `SessionOperation`, that turn belongs to the operation: it admits no host invocation, its turn and item notifications contribute only thread-level facts, and an error on it settles the attempt as failed. Admitting it as an invocation would publish activity under a scope Harness never created, which `validate_native_event` rejects as an ownership conflict. The native `contextCompaction` item also takes the host operation ID as its compaction ID, so the host attempt and native progress settle one record. Every adapter keeps this rule: Claude names its `/compact` attempt after the operation ID rather than after the input frame's uuid, and Copilot's `CompactionMonitor` maps the native start notification onto the operation ID, so a second identity would draw a second row for one compaction. A manual compaction releases the binding afterward, so later provider-initiated compaction keeps its native identity. Because `SessionPhase::Compacting` follows any Running compaction record, an attempt that ends without completion evidence, through a failed result, unconfirmed evidence, or lost worker observation, marks every Running root-thread compaction Unconfirmed.

If the provider returns an error from manual compaction, Harness saves its explanation on the failed row and reports `compaction_provider_failed`. It classifies the outcome before storing the text because an explanation on the native result can signal a decline (`compaction_declined`). A Codex thread error during compaction can also explain the failure through a live diagnostic. That diagnostic leaves the command outcome and the interrupted turn's handoff unchanged.

## Rollback

The `/undo` picker names the last exchange to keep. The controller sends the next current exchange as the host's first removal, so that exchange supplies the rollback availability, the file checkpoint, and the prompt to return. **Before first exchange** supplies the first current exchange as the removal boundary. Both rollback scopes use the latest exchange identity from the list to reject a selection whose history has advanced.

`/undo` offers conversation-only rollback, or rollback with file restoration when a checkpoint exists. The interaction list opens during a running turn as well, and lists every current exchange, the running one and a paused goal's parked exchange included. Every request the picker sends before a rollback is confirmed is served without the execution permit: `session.exchange.list`, `session.active.exchange.rollback.preview`, and the status read of `session.active.exchange.recovery` are `BrokerObserver::query` reads, and preparation, application, and the recovery actions are owner commands. A status read that reached `HarnessBroker::dispatch_stream` instead was refused by `acquire_request_broker` with "This operation requires a settled session" whenever a turn ran, which made `/undo` fail before its list opened. Every rollback command except undoing a file restore collects active execution before it reads history (`RollbackCommand::requires_collection`), which includes preparing a files preview: the preview compares the workspace with the retained history's closing checkpoint, and a running or paused exchange has written none. Preparation once skipped that collection, so a paused goal's open exchange made every files rollback fail with "rollback authority changed; prepare again". Choosing **Conversation and files** therefore stops a running turn before the preview appears, and the scope's description says so; the preview's Cancel then says that the turn already stopped and that nothing was rolled back. **Conversation only** has no preview, so the turn stops only when the user chooses it. Rollback then rewinds the provider conversation natively and restores the reverted prompt to the composer when the user wrote it.

The task survives a rollback that keeps its start. `rollback_keeps_task` compares the task's creation time with the retained exchanges: a retained exchange created at or after the task means its start stays, so `SessionTaskController::commit_rollback` keeps the task, and pauses it only when its status is `Running`, that is, when it would otherwise continue by itself; a task waiting for the user, such as a plan in review, stays exactly as it was. Otherwise the rollback removed the start and clears the task without recording a finish row. The same rule applied to each plan's creation time decides which plans the rollback removed: `commit_rollback` records every such plan as cancelled, so the snapshot's artifact list and the winbar count drop an accepted plan whose execution is the current task, or whose execution already completed, as they drop a plan cleared in review. Task and compaction notices owned by a rolled-back exchange leave the transcript with that exchange. The session name and derived fork marker still come from session metadata.

Rollback keeps the provider conversation and calls `ThreadRewind` at the last
usable boundary of the last retained exchange that reached the provider.
Provider settlement writes `turn.provider_boundary_id` for completed, interrupted,
and failed turns whenever the adapter confirms a native checkpoint. A retained
exchange with provider turns and no usable checkpoint blocks rewind.
`session.exchange.list` reports the same refusal the owner uses at preparation.
For a workspace restore, the target is the last kept exchange's closing
checkpoint, or the first exchange's baseline when the entire conversation is
removed. The commit revalidates the owning rows, retires the removed history and
its pending inputs, and records the native resume point together.
Codex maps the rewind to `thread/revert` before the turn after the checkpoint, and Copilot to `history.truncate` at the first primary `user.message` after it. Claude Code sends `rewind_conversation` to its idle process when its binding knows the first discarded prompt. When it cannot locate that prompt, it resumes at the checkpoint with `--resume-session-at`. Claude Code has no transcript entry before the first interaction, so its capability declares `conversation_rewind_requires_checkpoint`, and the first interaction is listed as unavailable instead of failing after confirmation with an interrupted restore. Claude also declares `conversation_rewind_stops_at_compaction`: a compaction boundary starts a new transcript chain, and the CLI resumes only at an entry of the chain it loads, so `rewind_target` refuses a checkpoint recorded before a compaction that may have replaced it. The compaction is either a row of an exchange or a session row, and it counts when it started at or after the end of the kept exchange's checkpointed turn; a compaction that stopped a turn which then ran again precedes that exchange's checkpoint and leaves it resumable. Antigravity's ACP integration lacks the `NativeConversationRewind` capability: the editor reports rollback as unsupported and the host rejects it before changing anything.

The rewind is idempotent, because an absent successor turn makes it a successful no-op, so a failed or uncertain attempt leaves history uncommitted and undo repeats the same request. File restoration stays with Harness checkpoints: `RollbackEffect::run` restores files under their journal first and rewinds afterward. A rewind failure after restoration leaves the journal incomplete, and restore recovery repeats both steps. That failure is `RollbackFailure::ConversationNotRewound`, whose message says that the files were restored and the conversation was not, and names **Continue interrupted restore** and **Restore pre-restore files** as the ways out; continuing the restore reports the same message when the rewind fails again. The journal reads incomplete for the whole restore, from the first file write until `commit_rollback_effect` marks it complete after the rewind, and a Claude Code rewind that resumes at a checkpoint can take seconds. An incomplete journal alone therefore cannot distinguish a running restore from an interrupted one, so `prepare_rollback_effect` takes a `RunningRestoreClaim` before the worker starts, the effect result carries it, and the commit releases it only after it completes or abandons the journal. `RestoreJournal::interrupted`, which feeds the snapshot's `restore_recovery`, and the recovery status's `pending` both exclude a claimed journal; a session's owner lives in one process, so a claim is process-local. While a rollback runs, the editor shows its own progress notice from the confirmation until the host answers, and a paused queue keeps its heading. When no current exchange remains, rollback and retraction release the automatic title owned by the discarded opening. The next opening can start naming again. Neither step undoes command, network, or other tool side effects. A task start or continuation carries Harness-authored instructions, so the transcript and the `/undo` picker show only its notice, such as `Execution started: <title>` or `The task was resumed`. Rolling back a goal or plan start returns the command that started it to the composer: `/goal <objective>`, since the objective is the goal's title, or `/plan <request>`. A plan's title holds only the request's first line, so `session.exchange.list` names the command as `task_command` on each task start (`ExchangeRollbackReview`), reading the request from the newest plan created at or before the exchange. Execution starts and continuations leave the composer untouched. The `harness_session_*` model tools read the same history: `harness_session_exchange_list` omits rolled-back exchanges, a direct read or search result from one carries `history: rolled_back`, and a task opening appears under the `harness` role, so a model asked how many messages the user sent does not count Harness notices or discarded turns. A failed rollback is reported as a notice and kept in `:messages`. Rolled-back exchanges leave the timeline but keep their records. Sessions outside Git cannot be restored, so enabling writes there requires confirmation.

## Out of scope

Harness adds providers only through the typed `Backend` contract and never scrapes terminals. The broker runs per Neovim process, so controlling a session from another editor would need a shared daemon with stronger lease coordination. Provider-local hooks and command policies can still reject a tool under Harness Allow, because backend-native policy stays authoritative outside the Harness protocol.


## Question ownership

The session owner loads the current question snapshot on attachment and keeps
it in memory through the session's live work. The snapshot holds each question's
originating exchange, task, content revision, and resolution. A live tool
callback uses its admitted invocation and the resident exchange to find its
native tool. Saved timeline readers use the question, option, and discussion
rows and their pinned text ranges. The asking tool identity places the question
next to its original call.

`forge-exchange::question` defines the question records. The
[question store](../../../rust/forge/crates/forge-harness-storage/src/question.rs)
reads and writes the records, interaction gates, saved display facts, and
plan answer receipts. Harness validates the active task and invocation,
prepares answer prompts, and applies the plan decision inside the same
transaction. Harness also formats saved discussion labels for the transcript
and historical picker.

A question mutation updates its owning rows, any pending provider inputs, and
the session's question revision in one transaction. The operation receipt stores
the request digest and committed revision under the session and operation ID.
An exact retry returns the current committed snapshot with the original
mutation applied once. Reusing the ID for a different request fails. Question
creation derives the returned IDs from the operation ID and their positions
in its batch.

The picker retains unsubmitted drafts and attachments by session, question ID,
and content revision. It captures the visible answer on the submit key so the
last answer can close the picker before Neovim reads the next key. The shared
prompt editor still checks the owner, pending configuration and attachment
imports. Confirming the final draft sends the whole batch to the host, which
validates every question revision before committing the answers. One invalid
entry rolls the batch back. The owner groups ordinary replies by task and queues
each complete group with its source transaction. An Ask aimed at a plan, review,
or interaction keeps its selected model and target. An explicit Continue
consumes the interaction's decisions and reserves its instruction in the live
command. Replacement owners begin with their own command state.

A normal provider input carries the current open questions and their content
revisions in `pending_questions`. The assistant can resolve, revise, or
withdraw a decision through the question tools. `question_ask` returns generated
IDs immediately by default. In Plan mode and with `wait: true`, it holds the
tool call open until every requested question is answered or withdrawn.

An answer destined for a live tool wait commits the same pending row as an
ordinary reply. The owner holds it from ordinary delivery while the tool waits
and while native tool completion is unconfirmed. A confirmed tool result
settles the exact held rows with the tool's terminal update. Abandonment,
interruption, or replacement releases the live hold so the next eligible turn
can carry a committed reply. Stop holds committed replies while the session is
idle. The question controller restores the stopped exchange IDs on attachment.
A late answer to a stopped chat stays in history. A late answer to a paused
task also enters its pending inbox. The task ID owns the reply across changes
to the entry ID. An opening request needs a matching task permit to carry it.
The owner checks every revision in a batch against the resident question index
before delivery. A held batch cannot start work or block resume. The
recipient deletes each sent row only after acceptance. If the provider
accepted a reply just before the owner died, the replacement can send that
same input again.

After a question mutation commits, the owner redraws the affected live exchange
and publishes the new snapshot. An exchange close retains its decisions and
discussion. Task cancellation or replacement retires its unanswered questions
and removes its owed replies in the task transaction. The next owner retires
questions whose live tool disappeared with the old exchange and preserves
answers already committed. Any eligible pending input then belongs to a new
exchange.

### UI observation subscriptions

Terminal inventories arrive through normalized provider events. Check catalog views subscribe to `checks_changed`, emitted after committed check updates, so ordinary streamed text does not reload the catalog. Resource toggles subscribe before command admission, match completion by operation identity, and perform one durable read after the receipt to cover attachment races. They do not repeatedly query settings. Host exits and failed requests provide connection diagnostics; the UI does not send health heartbeat queries. Local animation clocks, operation deadlines, and delayed retries after an actual failed request remain separate from state observation.

Picker `on_dispose` releases owned subscriptions on every close, including confirmation and silent replacement. `on_close(resume, reason)` remains the optional user-workflow callback; `reason` is `"user"` only for the user's own close key and `"programmatic"` for every other close, including replacement by `Picker.open`, so an owner can tell a dismissal from a displacement. `Picker.when_idle` runs a callback once no picker is open.

LSP requests observe cancellation, scope lease release, and tool-selection revisions through watch notifications. Structural analysis also observes the pending request lifetime, so dropping an editor request cancels its analysis without a periodic map lookup. Check workers consume the owner's cancellation stream and publish output only after new bytes arrive; the existing output coalescing delay does not wake or rewrite idle progress.

## Embedded resources

`Harness::in_memory()` builds an immutable resource snapshot from caller-supplied
documents, check definitions and permission rules. It owns no native runtime,
workspace directory, lease or history database. Use `checks()` for the effective
check configuration, `profiles()` for child selection and `session(&descriptor)`
to resolve skills for a provider's resource target.

```rust
let harness = forge_harness::Harness::in_memory()
    .skill("review", "Review the change.")
    .skill_file("review", "scripts/check.py", "print('ok')")
    .build()?;
let session = harness.session(&descriptor)?;
let prompt = session.expand_prompt("$review Inspect the changes")?;
```

The embedded and disk-backed paths share skill parsing, selection, prompt
expansion, command analysis and grant evaluation. The embedded catalog resolves
only declared paths. Its synthetic paths are for policy decisions and must
never be passed to an OS process. The live host retains filesystem discovery,
canonicalization, directory rules, invocation lifetimes and user approvals.

For assertions about persisted entities use the broker's typed `SqliteStore`
interface. A test client opens its own read-only handle. For standalone
history operations, `forge_harness_storage::database::in_memory()` initializes
one SQLite connection with the history schema. File objects, state leases and
reopening across owners still require a disposable root.
