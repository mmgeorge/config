# Harness child agents and inspection

Delegated work must not outlive its parent's authority or replay after a crash, and an agent reading session history must not gain that session's permissions. This chapter covers both: child conversations that run under a root session, and the read-only tools an agent uses to inspect sessions.

## Child ownership

`AgentCoordinator` owns child conversations per root session, including unique `/root/<name>` paths, durable `AgentTask` records, inboxes, follow-up queues, and cancellation. A child admission can reserve an execution slot immediately when capacity permits. It commits the agent, the parent `Delegation`, the queued child `Exchange`, and the task in one transaction, so a crash cannot leave a child without its parent record. Each child runs one task at a time and starts with fresh provider history in the shared workspace.

The broker resolves a replay through the task's unique session operation ID.
The provider selection worker reads the spawn parameters from the original
request it returns to the broker with the same authority and reply channel.
For a new admission, the broker stages one delegation on the retained parent and
removes that row and its indexes if the admission fails. An existing durable
parent with a matching source tail admits the delegation through the source
chain in the same transaction as the new child. A new host-created admission
exchange is stored with its opening.

The portable `subagent_limit` setting caps managed execution slots per root session and defaults to 8. The coordinator checks the limit when reserving, committing, and launching child work. The broker loads it at session open and applies edits after settings commit. Changing the limit wakes the owner to reconsider queued work. A reduction keeps existing slots occupied until their children release them.

Provider tool callbacks reach the coordinator through a 64-entry channel instead of the broker lock, and tool authority ends with the root turn. Children never receive delegation or root planning tools.

That channel also carries every child observation and completion, in order. A user's interrupt therefore takes effect before it is queued anywhere: `AgentCommand::capture` (`exchange/agent_command.rs`), which captures the editor's command at the request boundary, calls `AgentCoordinator::signal_user_interrupt` to set the child's cancellation and record the user as its interrupter when the captured target still names the child's latest task (`signal_user_interrupt_all` for `Ctrl-A`). The command then waits in the parent's command FIFO, behind any earlier child command, and in the channel; when it runs, the broker cancels the child's queued tasks and records the interrupt. Signalling only when the request joined the channel was not enough: an informational message ahead of it in the FIFO waited 33 seconds for the broker to reach it in the channel, and the interrupt waited behind that message while the child kept working. A model's interrupt is not signalled early, because only the broker authenticates it. Once a child's interruption is recorded, `HarnessBroker::apply_managed_agent_observation` still saves each event of its backlog to the child's exchange, so its transcript keeps every tool call it made, but publishes none of them; the child's completion publishes the final state.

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

Managed child cleanup checks the original durable native terminal before
settling an existing exchange. When that receipt covers the turn and tool
lifecycles, one transaction writes the cleanup outcome, closes remaining
activity, persists changed file callbacks, and updates the task and agent.
An interrupted child that still needs synthetic turn or tool settlement
commits those structural changes with the same outcome.

An established child with matching lifecycle, clock, and activity can settle
inside its retained timeline owner. The same revision removes its running
status row and publishes the stopped clock, while the agents picker reads a
fresh catalog from child records. A deferred publication, cancelled
follow-ups, or an incompatible timeline owner uses the session snapshot to
catch up. The last background child also uses the snapshot when its departure
can expose a different session phase.

A child never receives its parent's words as user text, because a model gives a user message the user's authority and the parent is another model. `HarnessBroker::begin_managed_agent` builds each task as `TurnKind::AgentTask`, which renders an `<agent_message type="new_task" from="/root">` and fixed instructions to carry the task out within the child's permissions. Messages that `agent_send` queued while the child was idle follow the task as `type="message"` elements, and the broker marks them attached to that task. `AgentProviderFactory::request` also sets `ProviderRequest::child_agent`, the standing `<agent>` section that names the child's path and parent and carries its profile instructions, so the profile survives compaction as every standing section does. The child's final response returns to the parent as a `final_answer` `<agent_message>`, and a provider's echo of it draws no row because it opens with a `<forge>` block (`Exchange::classify_native_input`).

`agent_send` to a running child first tries to steer the message into the running turn, but `ProviderBridge` admits a steer only with a journaled submission or a child result, and an agent message has neither. The steer is therefore rejected, the broker records `agent.message_queued`, and the message waits in the inbox until the child's next task. While it waits, the child's status row ends with `1 message waiting` (`StatusAgent::waiting_message_count` counts the inbox's `Queued` messages), so the message is visible before the child reads it.

The coordinator resolves the selected child and indexes its latest task by
agent ID. A send checks the original operation in that child's inbox and
publishes the receipt after committing its ordered row. Steering and the
retained message share the same text. State v106 keeps managed inbox rows
separate from the agent's identity. Dispatch attaches the exact rows carried
by the new task. A launch that never reaches a native turn returns those rows
to the queue, and startup recovery returns attachments of unfinished tasks
before settling their detached executions. These transitions preserve the
original operation ID, text, and position.

Two drains read that channel: the active root turn and the idle controller task. The idle task takes the broker lock for one command at a time through `drain_next_agent_command`, so a slow command, such as a child cleanup retry, does not also hold back the session requests and root events waiting behind the rest of the queue. The idle drain still applies child events and completions while a root turn runs, but it has no parent exchange to authenticate a model request against. It therefore hands any model request whose authority is still live to the turn through `AgentCoordinator::defer_to_foreground`, which the turn reads first. `AgentForegroundClaim`, held by each `ForegroundTransaction`, marks that a turn owns those requests. When the claim drops, the idle drain receives the leftovers and rejects them as unauthenticated. Before this hand-off, the idle drain could win the race and reject every `agent_spawn` with "agent request has no active authenticated root authority".

The idle drain settles each command independently. A child event or completion that fails is published as an error notice among the batch's events, and a completion is applied even when publishing its approval cancellations fails, because an unapplied completion leaves an execution with no runtime. `drain_next_agent_command` settles one command at a time so a caller can release the broker lock between commands. Once the lane is empty and no root turn holds the foreground claim, the drain launches every queued child that capacity now admits; the active root turn was previously the only poller, so an admitted child waited for the next root prompt. Every unfinished task that `has_active_task` and `has_unresolved_task` count can still reach a durable outcome, because no admitted task can wait behind a stopped child's authorization gate (see below). Those predicates once excluded such queued tasks so a parent would not park on them; the parent then finalized with an unsettled descendant, checkpoint settlement rejected it, and every later prompt failed on the same descendant.

The transcript records each delegation as one spawn event and summarizes finished children under the parent exchange's Agents root, while running children appear only in the status area; "Exchange content" and "Status" in [timeline.md](timeline.md) describe that presentation. Every view of a child reads one clock and one tally, those of its latest task's exchange: the status row, the summary row, and the child's heading render `Exchange::elapsed` and its `ToolCounter`, and `agent_summaries` gives the agents picker that exchange's accumulated `elapsed_ms`, the `running_since_ms` instant from which a running clock keeps counting, and the status row's own `tool_label`. A follow-up runs in a new exchange whose tally covers only that run, so for a child with more than one exchange `agent_summaries` also gives `run_tool_label`, the tally over every run, which the picker appends as `… across N runs`; the row once dropped a child's earlier tally after a follow-up. The Agents summary of one exchange names each child once, by its latest delegation in that exchange (`ExchangeProjector::agent_group`), and counts children rather than delegations; a child the parent ran twice was once listed twice with both results. The picker once measured the agent record from admission to its last update, which added startup and settlement time, so one child read `Ran 10s` in its row and `Completed in 14s` in the picker. The presentation draws a running child's clock from the retained timeline and the current time on every refresh. `apply_managed_agent_completion` holds the presentation lock from measuring the settle instant through publishing that settled clock inside the parent's entry. Any session reconciliation follows after release because building a snapshot also takes the lock. A refresh between the settle instant and the reconcile once drew the running child past its settled duration, so its heading ticked to `11s` and then settled at `Cancelled 10s`. `AgentSnapshot` carries the snapshot `revision` and `runtime_epoch` of the read that produced it, because the editor receives child lists in `agent_updated` events and in session snapshots and a list read earlier can arrive later; `agent_catalog.replace` keeps the newest list of one host run. Applying a stale list once showed a finished child as running again, and `Ctrl-X` in the picker then interrupted a child that had already completed. Managed children use the same retained native runner and `Turn.Completed` collection boundary as roots. Provider-observed children use `AgentEvent` summaries without acquiring managed execution authority. `Started` and `Updated` carry an `AgentActiveState`; `Finished` carries an `AgentOutcome`, so a finished observation cannot carry a running state. A summary alone does not certify child resource collection or invent child transcript items.

A managed child's native outcome also controls automatic continuation. A collected stop that requires authorization ends the current task without starting permission-timeout feedback turns. The reusable `Agent` retains `AgentContinuationPolicy::RequiresAuthorization` pointing to that original task; its native result and any host observation failure remain in the original exchange. `apply_managed_agent_completion` cancels every follow-up already queued behind the stopped task in the same `complete_agent_tasks` transaction that records the stop, marks each reported with an error naming the stopped task, and only then lets `AgentCoordinator::settled` release the execution, which refuses to release one with an unfinished follow-up. Admission rejects new work against a stopped policy with the typed `ContinuationRequired` error, which the model receives as a tool error naming the child and stopped task: `AgentCoordinator::reserve_followup` rejects it before reserving anything, and `agent_policy::admit` rejects it again inside the admission transaction, so a stop that lands after reservation cannot be bypassed. Informational `agent_send` messages and unrelated user input never authorize a stopped child. Explicit user admission, or an accepted original user input that carried that stopped child report, can acknowledge the exact stopped task. Report acknowledgement atomically marks the captured task reported and clears only its still-matching policy; it preserves the original failure and rejects a newer stop. Admission compares the captured authorization with the latest persisted policy inside the same transaction that admits the next task, so a stale reservation cannot clear a newer stop. Live admission rejects a policy that names a missing task or a task owned by another session or agent. Startup instead restores through `AgentCoordinator::restore`, which loads every task before it validates any policy, because an agent's policy can name a task listed after that agent's earlier tasks. Restore resets a policy whose task is missing or foreign to `Ready`, persists the repaired agent, and continues startup; the policy is derived continuation state, and a stale one previously made the session unopenable.

A child cancelled through Harness, by the user or by its parent's model, is not such a stop. The cancel was its requester's decision about that one child, so `continuation_blocked` blocks only on interrupted or failed reports, and the siblings' results continue the parent by themselves. `AgentCoordinator::interrupt` records which source asked, and `AgentSource::cancellation_reason` gives the cancelled report its error, so the parent reads `Cancelled by the user before it finished.` rather than the provider error that the interrupted runtime returned. `acknowledge_agent_result` marks a cancelled report reported once a turn receives it. Whether a report wakes the waiting parent is `AgentTask::starts_parent_continuation`, which reads the task's `cancelled_by`, the interrupter the broker records when the cancelled task settles: a report the user cancelled starts the continuation, also when the user cancelled every child with `Ctrl-A`, so the model can report or respawn; a lone report of a child the parent's own model interrupted does not, because the model made that decision during its turn, and the report travels with the next input. Every stopped child once suppressed continuation, so after the user cancelled one child the parent settled without its sibling's completed result, which reached the model only with the next prompt; later every cancelled report still needed a sibling result beside it, so after `Ctrl-A` the parent settled on its promise to report once the children finished, with nothing left to wake it.

A model-delegated child reports only to the turn that delegated it. `HarnessBroker::deliverable_child_results` drops an unreported result whose delegating exchange ended cancelled, failed, or interrupted, both when a new exchange starts and when a parent continues, because that exchange never resumes. Such a result once reached the next prompt's turn, whose model then reported on the earlier turn's children instead of its own work. A child cancelled together with that exchange is the exception: the next turn receives it once, and `agent_result` replaces its response and error with `AgentTask::STOPPED_REQUEST_CANCELLATION`, which says the child was cancelled with the stopped request and will not report. Without that notice the model still read its earlier spawn result as admitted work, and a later turn told the user it would report the cancelled children once they arrived.

The coordinator checks for work that can wake the parent by borrowing its task
records. When a turn can deliver reports, the broker captures immutable task
revisions in completion order. It checks parent eligibility outside the
coordinator lock and renders only the reports the next input or steer carries.
A steer retains the task revision through native acceptance so the broker can
acknowledge the exact report it sent.

Stop commits a parent exchange as `Cancelled` even when its provider turn has finished
and the parent is waiting for children. The owner retires queued child tasks, signals
active tasks, and captures their exact provider bindings before releasing the foreground
claim. The idle coordinator then collects child completions while process termination
runs independently of the Stop acknowledgement. Selected-child interruption retains
its own target and leaves the parent and siblings running. Internal reconfiguration
and shutdown retain their child collection and checkpoint rules.

`ObservedAgent` persists each native child under the original `BindingId` and
public `AgentId`. The public agent identity can differ from the `ThreadOwner`
identity Harness learns from the child thread the adapter derived with
`ThreadId::child`. The bridge supplies a registry-created
`ObservedAgentAssociation`. The broker and storage use that proof to resolve
the native scope. Each observed exchange owns its received `CompletedTurn`, and
child lifecycle summaries update their own state.

The disposable-state schema stores ancestry and the latest native publication in a
child head. It stores structural host and thread observations, independent
exchange headers, item metadata, text chunks, ordered source rows, and
historical tool placement in separate tables. The exchange row stores scalar
activity coordinates. Each tool row records its occupancy membership, so a
lifecycle update can close or extend the interval in the same transaction as
the tool record and publication boundary. These tables use
binding-qualified child ownership and cascade only with that child.
Observed children keep their own storage and fork capture continues to omit
their histories.

On an addressed update, the SQLite transaction validates the registered scope
and prior native publication, then commits the changed records with the new
publication boundary. An exact replay keeps the committed sequence, timestamp,
and ancestry. Storage checks relationships across the original binding at
registration and when the child learns a parent or owner. Reopen and explicit
projection recovery assemble the child from one committed snapshot.

Usage updates the addressed accounting report and verifies its ledger
fingerprint against the original turn. Model confirmations and diagnostics
update the original turn header. Instruction and skill reads append ordered
source records. Approval, retry, and file-change callbacks commit to their
original child and check their predecessor before applying the retained
receipt. Native turn settlement also reads the streaming messages and
unsettled tools selected by the observed item indexes. It commits the terminal
header and affected item metadata while leaving existing body chunks in place.
Thread observations append in binding sequence order and advance the retained
child's publication without changing the transcript revision.
Policy observations append in callback order even when timestamps coincide.
Before admitting a child's turn, the store reads just the callbacks for that
invocation. Each pending file effect is keyed by binding, child, invocation,
and callback. Host callbacks read just the previous record for that callback.
A durable child revision detects skipped pending edits even when callbacks
share a timestamp. An admission moves matching pending effects to the exchange
in the same transaction that commits the source and native cursor. Structural writes
serialize borrowed exchange and turn headers without visiting native message
bodies, tool output, or accounting reports owned by separate records.

The child indexes its admitted exchanges by stable identity. After committing
message changes or tool-output bytes, storage returns the reducer's accepted
update. The broker routes it to the existing exchange in the timeline and
updates its native publication boundary. Native user messages can append or
replace text on their original item. A previously unread message gains a
source row when its first foreign text becomes visible. Forge echoes stay
hidden, and submission replays keep the original consumption anchor. Turn
admission and ancestry changes can still require reconciliation.

Continuation reads the original task state and native turn headers for each
relevant descendant. A native descendant must match its parent's invocation
and binding.

For positively observed native processing, the adapter retains a separate child driver with its original reader and callback collection. Parent-turn completion does not wait for that independent child or close its callback authority. A successor root turn can start while late child content continues into the original child history. Only that child's own native terminal evidence and collection can publish its completion.

`ObservedAgentAvailability` records loss of host observation separately from the last native lifecycle. Binding failure or exclusive startup recovery marks observation unavailable and freezes the host display clock at its last native publication boundary. A native child's start and finish come from the delegating turn while its own items carry the child's scope, so the session execution runtime sends a root `Agent` lifecycle through the session inbox with the child's content rather than the foreground stream; on separate paths the broker once applied a child's first item before its start and failed the delegating turn. Evidence the broker still cannot place, other than a storage failure, marks only that child unavailable through `HarnessBroker::reject_observed_child` and leaves the turn and its siblings running. When a session's observation fails, the intake still publishes the closed binding's retirement, so a child left active by the failed turn stops its live clock instead of running on in the status area. It does not invent a native interruption, completion timestamp, or cleanup certificate. The binding fence also prevents late host-only effects from recreating an available record for a retired generation. A user's cancel of the delegating exchange is the one host-originated end: `HarnessBroker::cancel_observed_children_of` runs when the cancel reaches the foreground, either as the owner's cancel collection or as a `TurnCancelled` failure. A collection of the whole tree stops the same native turn, so `ExchangeStop` runs it as that collection starts: `/plan cancel`, which the editor sends as the task action `clear`, a task pause, a plan decision, and a tree-wide configuration change all reach the foreground as a restart collection, which once left the fence unset and let a stopped subagent's queued output settle its row as `completed`. A root-only reconfiguration such as compaction or a model change keeps native children observed. It finishes every live child of that exchange as `Interrupted`, which the transcript shows as `cancelled`, ends the child's open turns interrupted, and fences the exchange so the broker discards every later native observation of its children, tracing each as `agent.native_discarded`. The provider can deliver such observations after the cancel because the broker places child observations one publication at a time: on Copilot a subagent that finished a second before the stop reached the CLI still had its tool calls, raw final answer, and completed finish queued, and they streamed into the stopped turn and settled the row as `completed`. Committed host effects and host policy events still apply. A new turn of the same exchange lifts the fence. Native child history and nested ancestry render read-only, without managed send, follow-up, or interrupt controls.

Each child has its own checked `AgentId` and, when resolved, its own `ThreadId`. `AgentDescription` may receive parent, delegation, and thread metadata independently. A delegation names the existing parent thread, turn, and optional item; missing metadata never permits attaching late child output to the parent's current turn. `ConversationResolved` associates the child with its original conversation, and host ownership checks reject conflicting relationships.

## Tools

The portable `subagent_tools` setting is off by default, and `/agents on` and `/agents off` change it. The change commits at once, and every agent tool call reads the committed flag, so `agent_spawn` is refused as soon as the toggle turns the tools off. A provider receives the root's tool set when a turn starts, so a toggle during a turn ordinarily restarts that turn to replace it. While child work is running or queued, `ConfigurationCandidate::effect` classifies a toolset toggle (`/agents`, the LSP tools, or the session tools) as local instead: the running turn keeps its tool set, the children finish and report as usual, and the next turn start, which follows their settlement, receives the new set. The restart once finalized the parent that was waiting for its children over the unsettled delegation tree, which failed the exchange on the descendant guard and left the editor showing `Stopping`. A model, reasoning, context-window, service-tier, or resource change must restart the root turn, so while child work is admitted `ConfigurationCandidate::effect` classifies it as a tree replacement rather than a root-only one: the configuration's `ExchangeStop` interrupts the children and waits for them to settle under quiescence before it collects the root, as a user stop does. When that restart collection wakes a result the parent had parked for its children, `HarnessBroker::complete_foreground_native` settles it as a cancelled turn, because the reports it waited for never arrive, and finalization pauses the exchange for the restart instead of capturing a final checkpoint; the configuration command then runs the parent again on the new setting, and the model may delegate again. Finalizing that result as complete once captured the checkpoint while the children still ran, failed the exchange, restarted the provider, and lost the change. Enabling it exposes `agent_spawn`, `agent_send`, `agent_followup`, `agent_interrupt`, `agent_list`, `agent_activity`, and `agent_tool_output`. There is no wait tool. When a root turn ends with unfinished children, the exchange stays open, and Harness starts one continuation with their reports once they settle. New user input resumes the exchange immediately. The waiting root parks its deferred native result, as it does while child quiescence holds launches; only a coordinator revision (child activity or quiescence release), user input, or collection re-examines it. Before parking, the reducer re-read that result on every loop iteration, which spun the host while children or quiescence persisted. A stopped child no longer marks the parent exchange interrupted; only the parent's own stopped turn does. A stopped child that requires authorization suppresses that automatic continuation but not the wait: the exchange still stays open until its running siblings settle, because finalization captures a checkpoint that requires a settled descendant tree. The unreported sibling reports then travel with the next user input.

`agent_activity` returns at most 20 recent entries, five by default, without tool output. `agent_tool_output` reads at most 32,000 characters per call through references that validate ownership.

## Profiles

`AgentProfileStore` discovers Markdown definitions in `subagents/` under the same global and workspace Rulesync roots as skills and MCP. Frontmatter supplies each name, description, provider targets, and provider defaults. The Markdown body supplies the child instructions. Forge lists both sources when a name appears in both scopes, and spawning by name prefers the enabled workspace definition. Without an explicit name, Forge prefers `explore` when enabled, then the first enabled name in alphabetical order.

The picker saves enablement, provider, and per-provider model overrides in `settings.db`, keyed by source path and scope. It never rewrites Markdown. Rulesync `targets` guide the default provider but do not restrict the picker. A saved **Inherit** provider choice uses the parent session's provider even when it is not a Rulesync target. Read-only is the default. Set `forge.write_access` to `inherit` to copy the parent's write scope or `write` to require the parent to allow writes.

A saved model override replaces the definition's model settings as a unit. Choices absent from the override take the selected provider or model defaults, not the definition's settings or the parent's context tier. With no override, Forge uses the definition's provider-specific model settings, falling back to the parent's settings when the provider and model match or the provider's defaults otherwise.

`agent_spawn` and `session.agent.start` accept optional `access`. `read` removes writes even for a write-capable profile. `write` requires the selected profile and root to permit writes. Omission uses the selected profile's setting. `AgentProviderFactory::resolve` saves the resulting scope in the child selection.

Each child persists its resolved selection, so editing a definition or override does not change an existing child. Follow-up admission still requires an enabled definition with the child's saved profile name. Removed profiles, including names retired with `subagents.json`, remain visible in history but cannot accept follow-ups. `AgentProviderFactory::request` computes each dispatch's access through `agent::effective_access`: current root policy with write scope narrowed to the selection's if the selection is stricter. Approval mode narrows the same way. Read scope, directory grants, and sandboxing follow the current root.

## Repository reservations

Each managed child holds a shared source lock and its own process containment journal until it publishes its task result. Read-only and write-capable children can run beside one another up to the configured subagent limit. Independent operations requiring an exclusive source lock still wait for those reservations to release. Multiple children with write access operate on the same checkout, so their changes can overlap.

`AgentRuntime::run` derives the reservation's operation rights from the dispatched access policy. `ReservationState::authorize` rejects any `Write` borrow from a read-only child, including LSP edits and Prepare checks. A provider's sandbox determines whether the operating system also enforces read-only access for native process operations. Codex uses its native read-only sandbox for write-off when sandboxing is enabled.

## Interruption

User Stop targets the selected managed child's observed task. It cancels that child's queued work
and acknowledges the durable decision while the child's owner terminates and collects its provider.
The root and other children keep their own execution. Root Stop applies to all work owned by that
conversation. The live status excludes a stopped child's clock while its owner still holds cleanup.

Child approvals cancel only that child's requests on interruption, and the `approval_cancelled` events name exactly the requests that cancellation removed rather than an earlier snapshot of the pending list. Interrupting several children flags every target before any cleanup retry runs, then retries each retained process cleanup independently and reports every failure together; stopping at the first failed retry left later children editing the workspace under a cancel that had already reported failure. `/fork` rejects a root whose children still execute before it creates the forked session, because the native fork refuses an active thread and the copy would otherwise inherit live child rows that no runtime settles. Internal access changes collect child execution first, with a 30-second cleanup bound. A root turn that fails for another reason collects its own children before its terminal checkpoint: failure settlement sends the same interrupt for every child with an unfinished task delegated by that exchange, keeps servicing child completions, and prepares the checkpoint once none remain. It previously stopped servicing children and went straight to the checkpoint, whose descendant guard rejected the unfinished child, so the parent stayed finalizing. If the interrupt itself fails, settlement records that failure and lets the guard report the remaining child. Collection counts queued launches as well as running executions, so a transition whose child policy is Collect interrupts and durably cancels admitted work even when no execution slot is occupied; it skips only when no child work is admitted at all. A task cancelled before repository admission completes once as cancelled with nothing to collect. Once admission succeeds, `AgentRuntime::run` runs provider shutdown and collection after every failure, and the spawn fallback in `begin_managed_agent` never reports a cleanup failure, because the runtime fails only before acquiring resources or when its completion cannot be delivered. A child interrupted while its provider thread was still opening is an ordinary cancel. `ProviderBridge::shutdown` retires each owner before and after native shutdown, and the first pass can read the interrupted open's provisional interruption before the provider has joined it; it keeps that failure only when the owner is still unretired after native shutdown, because the second pass then reads the authoritative result. The provisional failure once became the child's cleanup error, which left the child `Closing`, failed the parent's stop as uncertain, and restarted the provider. A cleanup failure is recorded as the exchange's `finalization_error`, separate from the task's own error and state, and `release_child_cleanup` clears only that obligation when a retry succeeds, keeping the original failure and the continuation policy bound to it. On reopen, unfinished child tasks become interrupted and never replay.

## Session inspection

The root interaction exposes `harness_config` and seven `harness_session_*` tools through `tools/session/` and `tools/config.rs`, and the `forge-sessions` skill documents them. The portable `session_tools` setting is on by default, and turning it off removes the history tools but keeps `harness_config`. An aside session keeps the history tools regardless of that setting and additionally receives `origin_message` from `tools/origin.rs`; "Aside sessions" in [harness.md](harness.md) describes both.

Inspection uses read-only SQLite connections without migrations or leases. Reading another session requires authorization against its workspace, and that session's saved permissions never authorize the caller. Results go to a private temporary snapshot with opaque continuations, and page budgets bound each delivery, not the total size. Log inspection exposes only allowlisted diagnostic metadata, never prompts, credentials, or private reasoning.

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
