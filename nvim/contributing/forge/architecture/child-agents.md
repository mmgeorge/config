# Harness child agents and inspection

Delegated work must not outlive its parent's authority or replay after a crash, and an agent reading session history must not gain that session's permissions. This chapter covers both: child conversations that run under a root session, and the read-only tools an agent uses to inspect sessions.

## Child ownership

Embedded callers can register workspace definitions with
`Harness::in_memory().agent_profile(markdown)`. The resulting `profiles()` catalog
shares Markdown parsing, default-name selection, built-ins and provider model
defaults with `AgentProfileStore`. It rejects duplicate workspace names at build
time and resolves each request against the supplied root provider and catalog.
The disk store additionally discovers files and applies saved overrides.
Resolving a profile launches no child and grants no permissions. Child admission
still checks the selected model and the parent's authority.

`forge-thread-identity` derives the primary agent ID and maps each provider
thread to its Harness session and agent. The provider bridge uses that owner
to route live events. Exchange records and saved history resolve the same
identity without opening a binding or consulting a runtime map.

`AgentCoordinator` owns child conversations per root session, including unique `/root/<name>` paths, durable `AgentTask` records, inboxes, follow-up queues, and cancellation. A child admission can reserve an execution slot immediately when capacity permits. The writer allocates the child exchange ID and commits the agent, its assigning exchange link, and the operational assignment in one transaction. The coordinator publishes the allocated exchange only after the transaction commits. Each child runs one assignment at a time in the shared workspace.

Both `agent_spawn` and `session.active.agent.start` capture the profile's History and resolved provider before asynchronous preparation. The active scope's source override wins over `forge.history`, which defaults to Fork. Fresh shares only the permitted workspace. A matching provider can copy an immutable checkpoint through the last finished exchange, including a pinned ancestor checkpoint in an inherited conversation. Missing capability or checkpoint gives a fresh start. A failed copy rejects admission. Only a successful native copy sets `subagent.forked` and supplies a provider thread ID at admission.

A different provider receives a fitted text handoff of finished history. Harness freezes the source session and exchange boundary and the record together. `exchange.assignment_selection_json` holds that record for assignment one only. A null first value covers existing children, Fresh and native copies. Later manual assignments use that column for model selection. Replay resolves the original operation before profile lookup. Profile edits never replace a pending record.

Harness chooses the history mode and fits the handoff to its recipient. On the same read snapshot, `forge-harness-storage` follows the pinned fork lineage and reads the visible exchanges, turns, and messages from their owning rows. Its delegation writer checks the original operation ID before creating a child exchange. The pending handoff lookup keeps the frozen record available across a rejected submission until a native turn starts or completes successfully.

`forge-exchange` defines the saved child selection and built-in identity. Harness resolves built-in names against the active catalog. Storage writes the captured selection with the child session and commits each managed send with its pending input. Harness publishes the queue change after the transaction commits.

At launch Harness reads the first record until a child turn has started or completed successfully at the provider. A rejected submission leaves the record pending across reopen. A follow-up then carries it with the new assignment. Once accepted, retries and follow-ups continue the child's own thread. The child keeps its own authority throughout.

When agent tools are on, the parent reads the shared `multi-agent` skill before delegation. Checks and child execution exclude each other. The parent owns project validation and should end its turn when only delegated work remains.

The broker resolves a replay through the task's unique session operation ID.
The provider selection worker reads the spawn parameters from the original
request it returns to the broker with the same authority and reply channel.
The broker validates the parent and the reservation before committing the assignment. A fresh manual admission creates the parent opening, creates the child assignment, and closes the manual parent in one transaction. The live parent adopts the child reference after the transaction commits.

When the editor spawns a child or sends a follow-up independently of a root turn,
the host records the user's action as a completed exchange with no provider turn.
The same transaction writes the child's queued assignment. The child runs under
its separate session, and the next explicit root turn can receive its result.

Each child exchange records its assigning session, exchange, and native turn, if
one was active. Saved history reads these links to place each assignment among
the parent's native items and accepted check inputs. The assignment's timestamp
and child exchange ID keep the reference stable across live and saved views. The
parent's Agents summary reads child exchange summaries and opens the addressed
child transcript on demand. Full child history loads assignment instructions
from the child prompt stream.
Managed file effects retain normalized path identities beside the original
operation. The Agents summary can count distinct workspace paths from those
identities without loading patch content.

The portable `subagent_limit` setting caps managed execution slots per root session and defaults to 8. The coordinator checks the limit when reserving, committing, and launching child work. The broker loads it at session open and applies edits after settings commit. Changing the limit wakes the owner to reconsider queued work. A reduction keeps existing slots occupied until their children release them.

Provider tool callbacks reach the coordinator through a 64-entry channel instead of the broker lock, and tool authority ends with the root turn. Children never receive delegation or root planning tools.

That channel also carries every child observation and completion, in order. A user's interrupt therefore takes effect before it is queued anywhere: `AgentCommand::capture` (`exchange/agent_command.rs`), which captures the editor's command at the request boundary, calls `AgentCoordinator::signal_user_interrupt` to set the child's cancellation and record the user as its interrupter when the captured target still names the child's latest task (`signal_user_interrupt_all` for `Ctrl-A`). The command then waits in the parent's command FIFO, behind any earlier child command, and in the channel; when it runs, the broker cancels the child's queued tasks and records the interrupt. Signalling only when the request joined the channel was not enough: an informational message ahead of it in the FIFO waited 33 seconds for the broker to reach it in the channel, and the interrupt waited behind that message while the child kept working. A model's interrupt is not signalled early, because only the broker authenticates it. Once the broker commits a user Stop, it preserves the child's committed transcript and discards further native content. With indexed history it still commits the collected terminal for the original invocation so the assignment can settle. The child's completion publishes the settled state.

Each managed assignment opens a separate provider bridge. The child adapter
saves the native conversation ID from the opening binding under the child's
lease, even when no turn starts. Later identity events advance the same
binding's sequence. Assignment cancellation and completion cannot overwrite
that evidence. A follow-up resumes the saved child conversation.

The child adapter in `broker/ingest/child.rs` resolves the task and lends its
exchange to the same ingestion code that handles foreground turns. It returns
the exchange to its owner even if storage rejects an edit. Accepted changes
update the child's transcript and task activity. A child cannot advance the
root's context measurements or replace its live todos.

The broker applies child observations at the rate it can rebuild the agent snapshot, and children can report several times more events than that. Publishing the snapshot for each event let the broker fall behind without bound: in one session a child's native turn ended at 12:19:40, the user interrupted it at 12:19:47 while it still read as running, and the broker published its completion only at 12:19:56. `apply_managed_agent_observation` therefore applies and saves every observation in order but defers the snapshot while `AgentCoordinator::has_queued_commands` reports another child command waiting; `defer_agent_publication` marks the deferral, `prepare_agent_state` clears it because the snapshot it builds reads current state, and both drains (`drain_next_agent_command` and `poll_foreground_agents`) publish a pending deferral when they find the lane empty, so a backlog that ends in a command publishing nothing of its own still shows its latest state. The editor's agents picker marks an interrupted row `Cancelling` until the child settles, names an interrupt the host could not carry out, from the per-target `result` of the response, and names a child that finished before the interrupt reached it. A refusal or a lost race describes the child's state at that moment, so the picker drops the note when the child's status or run count changes, as when a follow-up starts it again, or after `AgentPicker.interrupt_notice_ms`.

Once a managed task is running and its earlier publications have caught up,
the broker applies committed messages and tool-output appends to the
child's existing timeline exchange. The agent catalog retains its task and
tool state and clock anchors. The broker publishes a fresh snapshot when a
queued observation still needs publication, the task changes state, or
the current projection cannot apply the item update.

A fresh foreground spawn can publish before launch by appending the committed
delegation and queued child to the retained parent. The broker reads the
addressed child exchange and updates its timeline route and status row in one
revision. The agents picker still receives a complete catalog and summary from
child records. A deferred publication, replay, or incompatible parent
projection uses the session snapshot to catch up.

Managed children collect native terminal evidence through the same runner as
roots. A child with a running background terminal keeps its stream open after
the provider turn ends. The broker releases the wait after it commits the last
owned terminal's outcome or an explicit child Stop starts cleanup. It then
commits the child exchange close, summary, and parent report together. A close
after interruption also settles any unfinished turn and tool rows it owns.

The child runtime keeps the work failure and each shutdown attempt separate
until the broker closes the assignment. A successful retry releases the slot
but still reports the first failure. If the retry fails, the broker saves both
attempts in the exchange close diagnostic. Live and recovered parent reports
include that diagnostic alongside the task error and any cancellation reason.
The parent receives safe text. Native payloads stay in the owning process.

An established child with matching lifecycle, clock, and activity can settle
inside its retained timeline owner. The same revision removes its running
status row and publishes the stopped clock, while the agents picker reads a
fresh catalog from child records. A deferred publication, cancelled
follow-ups, or an incompatible timeline owner uses the session snapshot to
catch up. The last background child also uses the snapshot when its departure
can expose a different session phase.

A child receives its assignment and parent messages as `<agent_message>`
elements under the child's own permissions. The standing `<agent>` section
names the child's path and parent and retains its profile instructions across
compaction. The child's final response returns to the parent as a
`final_answer` element. The presentation suppresses a provider echo of that
input because it opens with a `<forge>` block.

An assignment starts a child run. It is separate from a Harness workflow such
as `/goal`. The broker records messages against the latest unfinished assignment,
or without an assignment while the child is idle. A live send cannot pass an
earlier pending message or a queued follow-up. When an assignment starts, its
`assignment` element follows older messages and precedes messages sent after
its admission. Messages for a later assignment stay queued. The attributes
`assignment_id` and `sent_at_ms` identify the exchange and admission time.
Admission order decides placement even when timestamps tie.

`agent_send` commits the recipient's typed pending message and the original
operation receipt together. The receipt keeps `delivery: queued` and the
original assignment in `task_id`. Its `outcome` field reports the live
attempt as `steered`, `pending`, or `unconfirmed`. An exact retry returns the same
identity without dispatching again. A running child can take the message
through its live provider turn. On explicit steering acceptance the broker
saves the outcome and deletes the addressed message in one transaction.
Lost acknowledgement or a failed write leaves acceptance unconfirmed.
At the start of an assignment, dispatch includes queued messages in
recipient order and records their exact
IDs in the invocation scope. A native start or confirmed completion deletes
those IDs in the evidence transaction. If the provider never confirms the
input, the original rows keep their sender, text, and queue position.

Startup selects the latest root conversation for the workspace and provider.
The indexed store filters managed child records before projecting the session
list, so a child's more recent activity cannot change which conversation
startup opens. The root's agent catalog addresses each child independently.

On reopen, the root acquires its managed children's runtime locks before
settling their saved history. Recovery interrupts unfinished assignments in
descendant order, preserving recorded terminal evidence. It commits the
resulting reports to the assigning sessions' pending queues. Messages whose
input was never confirmed stay queued. Recovery closes the parent exchange
after settling its children and keeps any committed workspace checkpoints.
A later prompt opens a new exchange and can carry the queued reports.

Two drains read that channel: the active root turn and the idle controller task. The idle task takes the broker lock for one command at a time through `drain_next_agent_command`, so a slow command, such as a child cleanup retry, does not also hold back the session requests and root events waiting behind the rest of the queue. The idle drain still applies child events and completions while a root turn runs, but it has no parent exchange to authenticate a model request against. It therefore hands any model request whose authority is still live to the turn through `AgentCoordinator::defer_to_foreground`, which the turn reads first. `AgentForegroundClaim`, held by each `ForegroundTransaction`, marks that a turn owns those requests. When the claim drops, the idle drain receives the leftovers and rejects them as unauthenticated. Before this hand-off, the idle drain could win the race and reject every `agent_spawn` with "agent request has no active authenticated root authority".

The idle drain settles each command independently. A child event or completion that fails is published as an error notice among the batch's events, and a completion is applied even when publishing its approval cancellations fails, because an unapplied completion leaves an execution with no runtime. `drain_next_agent_command` settles one command at a time so a caller can release the broker lock between commands. Once the lane is empty and no root turn holds the foreground claim, the drain launches every queued child that capacity now admits; the active root turn was previously the only poller, so an admitted child waited for the next root prompt. Every unfinished task that `has_active_task` and `has_unresolved_task` count can still reach a durable outcome, because no admitted task can wait behind a stopped child's authorization gate (see below). Those predicates once excluded such queued tasks so a parent would not park on them; the parent then finalized with an unsettled descendant, checkpoint settlement rejected it, and every later prompt failed on the same descendant.

Within a parent exchange the transcript labels each child's first assignment
**Spawned** and later assignments **Resumed**. Live and saved rows share
`forge_transcript::agent::agent_reference_label`. It displays the child's
numeric suffix as `#1` and appends the selected model with its speed icon.
Each assignment keeps its original name and navigation target.

The closed **Agents** fold summarizes each child's latest assignment in original child order. Running children appear in [status](timeline.md#status). Every view of a child reads one clock and one tally, those of its latest task's exchange: the status row, the summary row, and the child's heading render `Exchange::elapsed` and its `ToolCounter`, and `agent_summaries` gives the agents picker that exchange's accumulated `elapsed_ms`, the `running_since_ms` instant from which a running clock keeps counting, and the status row's own `tool_label`. A follow-up runs in a new exchange whose tally covers only that run, so for a child with more than one exchange `agent_summaries` also gives `run_tool_label`, the tally over every run, which the picker appends as `… across N runs`; the row once dropped a child's earlier tally after a follow-up. The picker once measured the agent record from admission to its last update, which added startup and settlement time, so one child read `Ran 10s` in its row and `Completed in 14s` in the picker. The presentation draws a running child's clock from the retained timeline and the current time on every refresh. `apply_managed_agent_completion` holds the presentation lock from measuring the settle instant through publishing that settled clock inside the parent's entry. Any session reconciliation follows after release because building a snapshot also takes the lock. A refresh between the settle instant and the reconcile once drew the running child past its settled duration, so its heading ticked to `11s` and then settled at `Cancelled 10s`. `AgentSnapshot` carries the snapshot `revision` and `runtime_epoch` of the read that produced it, because the editor receives child lists in `agent_updated` events and in session snapshots and a list read earlier can arrive later; `agent_catalog.replace` keeps the newest list of one host run. Applying a stale list once showed a finished child as running again, and `Ctrl-X` in the picker then interrupted a child that had already completed. Managed children use the same retained native runner and `Turn.Completed` collection boundary as roots.

For indexed history, the catalog and workspace attribution resolve each
assignment through the child exchange's assigning exchange ID and the child session's typed ancestry.
They keep the child's own session and invocation identities. Saved tool rows
carry headings, outcomes, and file changes. The catalog combines assignment
tallies across runs.

A managed child's native outcome controls automatic continuation of its current assignment.
When a child stops, the broker records that outcome and cancels its queued follow-ups. The
coordinator releases the child's execution slot after those assignments have settled. A later
parent exchange can assign fresh work to the same child conversation. Admission checks the
child's owner, permissions, execution capacity, and pending cleanup.

### Parent result inbox

Finishing a child exchange writes its summary and a typed `ChildReport` in the
assigning session's pending queue. The report carries the assigning exchange
ID, the child's final response or terminal diagnostic, and an ID derived from
the child exchange. Repeating a completed close preserves the original result
and queue position, even if the recipient has already accepted the report.

The parent and its children have independent execution lifetimes. A finished
parent turn releases execution while the exchange remains open for admitted
child work and undelivered results. The exchange owner schedules child reports
and check results from the pending inbox. It can steer a ready result into an
active turn or include pending results in the next turn, with or without user
input. Each invocation scopes the exact rows it carries. Accepted inputs retire
their addressed rows, and the queue retains results from launches that end before
acceptance.

Stop leaves unaccepted child reports queued. Cancellation reports produced as
its children settle can reach a later prompt in that session. A failed parent
collects its children before committing its own close and checkpoint.

Stop commits a parent exchange as `Cancelled` even when its provider turn has finished
and the parent is waiting for children. The owner retires queued child tasks, signals
active tasks, and captures their exact provider bindings before releasing the foreground
claim. The idle coordinator then collects child completions while process termination
runs independently of the Stop acknowledgement. Selected-child interruption retains
its own target and leaves the parent and siblings running. Internal reconfiguration
and shutdown retain their child collection and checkpoint rules.

## Provider-native children

Forge admits a child through the managed delegation tools or session controls.
Each managed child owns a provider binding and receives its own callback
authority. A provider's native child announcement grants no Harness execution
authority. The bridge discards native child lifecycle events and output scoped to
a child thread in the same session, so that content cannot become part of the
delegating turn.

## Tools

The portable `subagent_tools` setting is off by default, and `/agents on` and `/agents off` change it. The change commits at once, and every agent tool call reads the committed flag, so `agent_spawn` is refused as soon as the toggle turns the tools off. A provider receives the root's tool set when a turn starts, so a toggle during a turn ordinarily restarts that turn to replace it. While child work is running or queued, `ConfigurationCandidate::effect` classifies a toolset toggle (`/agents`, the LSP tools, or the session tools) as local instead: the running turn keeps its tool set, the children finish and report as usual, and the next turn start, which follows their settlement, receives the new set. The restart once finalized the parent that was waiting for its children over the unsettled delegation tree, which failed the exchange on the descendant guard and left the editor showing `Stopping`. A model, reasoning, context-window, service-tier, or resource change replaces the root turn. While child work is admitted, `ConfigurationCandidate::effect` classifies it as a tree replacement. The configuration's `ExchangeStop` settles the children under quiescence before it collects any remaining root work and starts the parent again with the new setting. Enabling child tools exposes `agent_spawn`, `agent_send`, `agent_followup`, `agent_interrupt`, `agent_list`, `agent_activity`, and `agent_tool_output`.

When a root turn ends before its children finish, the exchange releases the execution permit and continues to show **Working**. Eligible user input can start its next turn. Checks and children deliver results through the same pending-message inbox. The owner batches ready results into the next turn or steers them into the active turn. A child cancellation or failure produces a report through that same path. The exchange closes once its turn, descendant work, checks, and result deliveries settle.

`agent_activity` returns at most 20 recent entries, five by default, without tool output. `agent_tool_output` validates the call reference against the original child run and reads at most 32,000 characters per call while the exchange is resident.

## Profiles

When `agent_spawn` is available, the permissions section includes the enabled
profile names, descriptions and default from that invocation's resolved schema.
A catalog change updates the section even on a thread with fixed registration.
Spawn still validates the selected profile against current settings.

`AgentProfileStore` discovers Markdown definitions in `subagents/` under the same global and workspace Rulesync roots as skills and MCP. Frontmatter supplies each name, description, provider targets, and provider defaults. The Markdown body supplies the child instructions. Forge lists both sources when a name appears in both scopes, and spawning by name prefers the enabled workspace definition. Without an explicit name, Forge prefers `explore` when enabled, then the first enabled Markdown profile in alphabetical order.

Built-ins reserve their names in the Rust catalog. Callers select them by name, and the profile store overlays enablement, provider, and model settings using a stable built-in ID. The general-purpose `worker` inherits the parent's write scope and saves its fixed instructions with the child's selection.

`plan-implementor` uses the active Implement state's plan ID and revision to find the immutable submitted snapshot. With workspace-only read access, Forge includes the accepted design in the prompt so the child can use it under its existing filesystem scope. Forge prepares the prompt before admitting each assignment and checks the captured task revision before dispatch. Forge sends the prompt in the assignment's `<instructions>` block. The parent-supplied workstream remains an `<agent_message>`, and the parent retains task authority. The rendered prompt is execution state. Recovery settles work whose owner was lost.

The picker saves enablement, child provider, and model overrides in `settings.db`, keyed by built-in ID or by source path and scope. The active profile mode is a host preference shared across sessions. Global mode reads the existing override keys. Provider mode uses a separate key namespace for each root provider and falls back to the built-in and Rulesync defaults. Model overrides within either mode are keyed by the child provider. Profile lists and spawn resolution read the same mode, and each edit carries the mode of the picker that captured it.

The picker never rewrites Markdown. Each profile's provider choice is **Inherit**, **Default**, or a specific provider. **Inherit** copies the parent session's provider, model, reasoning effort, context tier, and service tier, even when that provider is not a Rulesync target. **Default** is available only for Markdown profiles and is their initial choice. It selects the parent's provider when the Rulesync `targets` include it, otherwise the first selectable provider they include, otherwise the parent's provider. It applies the definition's model settings for that provider. Saving **Default** removes the saved provider choice. Built-ins start on **Inherit**. Rulesync `targets` do not restrict the picker. Markdown profiles default to read-only. Set `forge.write_access` to `inherit` to copy the parent's write scope or `write` to require the parent to allow writes.

Model overrides exist only for a specific provider. `agent.profile.save` rejects one while the choice is **Inherit** or **Default**, and the snapshot omits any override saved earlier for a provider that is not currently selected. A saved model override replaces the definition's model settings as a unit. Choices absent from the override take the selected provider or model defaults, not the definition's settings. With no override, Forge uses the definition's provider-specific model settings, then the provider's defaults. Only **Inherit** uses the parent's model settings.

`agent_spawn` and `session.active.agent.start` accept optional `access`. `read` removes writes even for a write-capable profile. `write` requires the selected profile and root to permit writes. Omission uses the selected profile's setting. `AgentProviderFactory::select_spawn` captures the resulting scope. The broker rechecks access before reserving the child.

Each child persists its resolved selection, so editing a definition or override does not change an existing child. Follow-up admission still requires an enabled definition with the child's saved profile name. Removed profiles, including names retired with `subagents.json`, remain visible in history but cannot accept follow-ups. A running child never follows the root's settings. `AgentProviderFactory::resolve` captures the root's access policy (read scope, directory grants, sandboxing, and the resolved write scope) and approval mode in the child's selection at spawn, and `AgentProviderFactory::request` builds every dispatch from that snapshot alone. `AgentRuntime::run` does not intersect the child's write scope with the root's at dispatch, and the permission coordinator keys a child's directory policy and write-scope limit by the child's own session, so a root's `apply_write_scope` and `desired.access` never reach it. Narrowing the root, switching its approval mode, or turning its toolsets off leaves existing children unchanged, and a child spawned afterwards captures the root's settings at that moment. Children never receive the session-history tools.

The shared child prompt editor binds its model choices to the selected profile or child. Manual spawn resolves them when it creates the child's selection. A follow-up can carry its own resolved model in the existing assignment-opening record, so a queued assignment uses the settings selected for it. An informational message can reach the active assignment through native steering. Sending to an idle child leaves it idle. Child requests retain selected file paths as references in the text they deliver.

The `subagent` row stores the spawn-time profile, model controls, instructions, and access ceiling. The child session supplies its provider and fixed task name for the `/root/<name>` address. Reopening joins these rows across the root's child tree to restore captured profiles. The child's selection also holds the access policy and approval mode captured at spawn, and the current root does not change them. Follow-up controls belong to the child exchange that received them. The child's immediate spawning parent stays fixed across follow-ups, while each child exchange records the exchange that assigned that work.

## Repository reservations

Each managed child holds a shared source lock and its own process containment journal until it publishes its task result. Read-only and write-capable children can run beside one another up to the configured subagent limit. Independent operations requiring an exclusive source lock still wait for those reservations to release. Multiple children with write access operate on the same checkout, so their changes can overlap.

`AgentRuntime::run` derives the reservation's operation rights from the dispatched access policy. `ReservationState::authorize` rejects any `Write` borrow from a read-only child, including LSP edits and Prepare checks. A provider's sandbox determines whether the operating system also enforces read-only access for native process operations. Codex uses its native read-only sandbox for write-off when sandboxing is enabled.

## Interruption

When the owner defers configuration for active children, the coordinator refuses new spawn and follow-up reservations from the same exchange. Existing reservations and queued assignments can finish. Ctrl-I preserves the hold across root replacement. The owner releases it on completion, cancellation or shutdown.

User Stop targets the selected managed child's observed task. It cancels that child's queued work
and acknowledges the durable decision while the child's owner terminates and collects its provider.
The root and other children keep their own execution. Root Stop applies to all work owned by that
conversation. The live status excludes a stopped child's clock while its owner still holds cleanup.

Ctrl-I interrupts the root provider turn to deliver pending steers in a replacement turn
within the same exchange. Each child has its own provider invocation and continues running.
Child messages use the usual delivery path while the root collects the interrupted turn or starts
its replacement. Checks also keep their original exchange and can report after the replacement starts.

Child approval cancellation removes only the interrupted child's pending requests. Indexed history closes each wait with the same scoped cancellation the coordinator delivers to the provider stream. Whichever path commits it first publishes the result once. Interrupting several children flags every target before any cleanup retry runs, then retries each retained process cleanup independently and reports every failure together; stopping at the first failed retry left later children editing the workspace under a cancel that had already reported failure. `/fork` rejects a root whose children still execute before it creates the forked session, because the native fork refuses an active thread and the copy would otherwise inherit live child rows that no runtime settles. Internal access changes collect child execution first, with a 30-second cleanup bound. A root turn that fails for another reason collects its own children before its terminal checkpoint: failure settlement sends the same interrupt for every child with an unfinished task delegated by that exchange, keeps servicing child completions, and prepares the checkpoint once none remain. It previously stopped servicing children and went straight to the checkpoint, whose descendant guard rejected the unfinished child, so the parent stayed finalizing. If the interrupt itself fails, settlement records that failure and lets the guard report the remaining child. Collection counts queued launches as well as running executions, so a transition whose child policy is Collect interrupts and durably cancels admitted work even when no execution slot is occupied; it skips only when no child work is admitted at all. A task cancelled before repository admission completes once as cancelled with nothing to collect.

After admission, `AgentRuntime::run` fences execution, shuts down the child's private adapter and joins the execution registry. If collection fails, `SessionExecutionRegistry::terminate_confirmed` targets that child's native binding and joins the remaining driver work before a second collection attempt. A joined driver can still report an observation failure. The assignment retains the diagnostic even when the retry collects all resources. Unconfirmed native termination, outstanding background work or failed adapter shutdown keeps the worker in `Closing` with its execution slot and session lease reserved. A later interrupt retries collection. On reopen, unfinished child tasks become interrupted and never replay.

`check_run` checks child activity and holds new launches under the same coordinator lock. A turn that began while children were running can start checks after they settle. If a worker still owns cleanup, the rejection names the worker and its state.

Root Stop acknowledges cancellation before collection finishes. During collection,
the Stop worker keeps child launches fenced until the child workers commit their
terminal results. The parent then closes over those committed child exchanges.

## Session inspection

The root interaction exposes `harness_config` and seven `harness_session_*` tools through `tools/session/` and `tools/config.rs`, and the `forge-sessions` skill documents them. The portable `session_tools` setting is on by default, and turning it off removes the history tools but keeps `harness_config`. An aside session keeps the history tools regardless of that setting and additionally receives `origin_message` from `tools/origin.rs`; "Aside sessions" in [harness.md](harness.md) describes both.

Inspection uses a read-only SQLite snapshot under the state version lease. It does not acquire a session owner lock. Reading another session requires authorization against its workspace, and that session's saved permissions never authorize the caller. Results go to a private temporary snapshot with opaque continuations, and page budgets bound each delivery, not the total size. `forge_trace::InspectionRecord` discards private fields while decoding each log record. Log inspection filters the retained diagnostic metadata by time, event, and exchange before writing a page. Rotated fragments must form a complete record before filtering.

History inspection selects the addressed exchange in its owning session. A child with copied native context has its own local exchanges. Saved tool inspection reports the tool's descriptor, outcome, and file changes.

The log reader captures each retained segment's byte length and keeps its open file
handle. It reads backwards from the current file into older rotations. Each request
decodes at most `limit` entries, defaulting to 1,000; continuations consume the next
older batch without scanning the full log first. Each log batch is returned complete,
including large Unicode records, independently of other inspection tools' byte budget.
Completed batches retain their boundaries so replaying a cursor returns the same page.
Concurrent appends stay outside the captured extent, and rotation renames files so
readers retain their original segments. Cancellation is checked between records;
live settings and read authority are rechecked before publication. Truncation or a
decode failure invalidates the cursor and fails explicitly instead of skipping entries.
