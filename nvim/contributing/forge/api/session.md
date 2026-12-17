# Session methods

The transport metadata comes from the shared contract. Each entry summarizes the inspected handler.

`session.active.*` calls require the named session's existing local controller. Initialization, New, and Resume can acquire a controller. Catalog and saved reads use shared services. Unload can return its stopped epoch on a retry after collection.

All calls inherit the [request lifecycle and failure contract](lua-client.md#requestspec-callback-progress). Method failures do not select another session or close an otherwise valid connection.

## `session.active.agent.followup`

Submit follow-up work to an existing agent.

- **Context:** Explicit existing session/provider.
- **Input:** target and message.
- **Result and effects:** Returns the follow-up operation result.
- **Boundary:** The agent's current lifecycle determines whether work starts or is queued.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Requires nonempty `target` and `message` strings. The target resolves within this root session. Returns `agent`, `task` and the `command_result` receipt after durable admission. The child retains its conversation and receives a new assignment, queued if earlier work is active. Repeating the same operation and work returns the existing result. Reusing an operation identity with different target or text fails. Unknown targets, invalid profiles, capacity, and persistence failures remain explicit. Supply a stable `operation_id` string for recovery. Omission generates a new UUID, so a repeated request without that identity cannot establish replay equivalence.

## `session.active.agent.interrupt`

Interrupt an explicitly identified agent.

- **Context:** Explicit existing session/provider.
- **Input:** Target agent and optional captured task identity.
- **Result and effects:** Returns the interruption operation result.
- **Boundary:** Interrupting does not erase the agent's recorded history.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Requires nonempty `target` (string). Pass the captured `task_id` to bind the operation to the selected child task. The service rejects a stale task identity and leaves the successor running. Returns `{ "status": "interrupting", "target": target }` after recording the interruption within the selected root session. Provider cleanup can continue after acknowledgement. Committed child history remains visible. Unknown targets and cancellation failures are explicit. Supply a stable `operation_id` string for recovery. Omission generates a new UUID, so a repeated request without that identity cannot establish replay equivalence.

## `session.active.agent.interrupt_all`

Interrupt the selected session's agents.

- **Context:** Explicit existing session/provider.
- **Input:** The explicit parent-session context.
- **Result and effects:** Returns the aggregate interruption operation result.
- **Boundary:** The scope is this session's agents, not unrelated host sessions.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Accepts an empty parameter object. Returns `{ "status": "interrupting" }` after requesting interruption for each managed child in this root session. The primary agent and unrelated root sessions are outside that iteration. A child interruption failure stops the call and can leave earlier interruption requests already applied. The response does not establish provider cleanup completion. Supply a stable `operation_id` string for recovery. Omission generates a new UUID, so a repeated request without that identity cannot establish replay equivalence.

## `session.active.agent.message.send`

Send a message to an existing agent.

- **Context:** Explicit existing session/provider.
- **Input:** target and message.
- **Result and effects:** Returns the routed agent-operation result.
- **Boundary:** A message is distinct from starting a new agent or resuming an idle one.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Requires nonempty `target` and `message` strings. Returns the saved message object with `id`, `ordinal`, `message`, `delivery`, `task_id`, and `created_at_ms`. Delivery is `steered` when an active provider accepts native steering, otherwise `queued` for an input boundary. This does not start an idle child or create a follow-up task. Repeating the same identity/text returns the saved message. Different text under that identity fails. Unknown targets and persistence failures are explicit. Provider steering rejection retains the message as queued. Supply a stable `operation_id` string for recovery. Omission generates a new UUID, so a repeated request without that identity cannot establish replay equivalence.

## `session.active.agent.model.list`

List models usable for a child agent.

- **Context:** Explicit existing session/provider.
- **Input:** provider and the explicit parent-session context.
- **Result and effects:** Returns the agent-model catalog.
- **Boundary:** Provider availability and discovery failure remain explicit.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Requires `provider` (string), parsed as a supported backend kind. Returns an array of [BackendModel](runtime-schemas.md#backendmodel) for launching a child using the current session's workspace/access policy. Discovery may contact or launch that provider and has a 30-second deadline. It does not create a child agent or send a prompt. Unknown providers and discovery failures fail explicitly. It emits no request progress.

## `session.active.agent.start`

Start an agent within the selected session.

- **Context:** Explicit existing session/provider.
- **Input:** The agent launch request accepted by the coordinator.
- **Result and effects:** Returns launch information and ensuing agent state.
- **Boundary:** The agent receives its own execution identity under the parent session.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Requires nonblank `text` and accepts optional `profile`, `access`, `attachments` and model `selection`. `access: "read"` removes write authority and `access: "write"` requires write access from both the parent and the profile. Omit `access` to use the profile setting. The profile selects the child provider, model defaults and History. A caller-supplied `fork` fails decoding. Fork copies a usable native checkpoint or sends finished history as a text handoff across providers. Fresh, empty history or a missing same-provider checkpoint starts a new conversation. A copy failure rejects admission. Returns `agent`, `task` and the `command_result` receipt after durable admission. Repeating the same operation and captured work returns that result. Reusing the identity for different work fails. Admission may queue provider execution. Profile/provider resolution, capacity, persistence, and ownership failures remain explicit. Supply a stable `operation_id` string for recovery. Omission generates a new UUID, so a repeated request without that identity cannot establish replay equivalence.

## `session.active.approval.resolve`

Resolve a pending approval.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** The approval identity and selected decision.
- **Result and effects:** Returns approval/control state.
- **Boundary:** The decision applies only to the identified live approval.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `control`. Recovery: `session_command`.

### Contract

Requires `approval_id` and `answer_list` (array of [ApprovalAnswer](runtime-schemas.md#approvalanswer), each with `item_id` and `choice_id`). Answers select choices from that pending approval's [ApprovalRequestView](runtime-schemas.md#approvalrequestview). Returns `{ "resolved": true, "approval": ... }` with the resolved view. The permission coordinator validates item/choice ownership, records permitted grants, removes the pending request, and resumes its waiting operation. Missing, expired, wrong-owner, or invalid choices fail. This can authorize the operation represented by the approval, so callers must not substitute choices from another request. Resolution is not proof that the subsequent operation completed.

## `session.active.check.complete`

Complete the automatic-check continuation boundary.

- **Context:** Explicit existing session/check owner.
- **Input:** The selected session/check continuation context.
- **Result and effects:** Returns the resulting session state and continuation events.
- **Boundary:** This can resume waiting workflow work rather than merely querying status.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/checks/tools.rs`](../../../rust/forge/crates/forge-harness/src/checks/tools.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

No parameter fields. Reconciles automatically owned check completion with the session's task lifecycle and returns [BrokerSnapshot](runtime-schemas.md#brokersnapshot). It starts no arbitrary caller-supplied command. Check outcomes can reserve additional task work, retain a blocked/paused execution, or retire a completed task. Required gate/configuration, storage, and cleanup failures remain explicit. The response describes settled native check state, not completion of later reserved provider work.

## `session.active.check.editing.set`

Set whether check configuration editing is enabled.

- **Context:** Explicit existing session/check owner.
- **Input:** enabled boolean.
- **Result and effects:** Returns the resulting check-editing state.
- **Boundary:** This toggles editing state, not check execution.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/checks/tools.rs`](../../../rust/forge/crates/forge-harness/src/checks/tools.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Requires `enabled` (boolean). Returns `{ "check_editing": enabled }` after saving the conversation-scoped setting and publishing it to the observer. It does not run checks, start a prompt, or cancel an active turn. Concurrent settings revision changes and persistence failures fail the request.

## `session.active.check.list`

Read the session's check catalog and current selection.

- **Context:** Explicit existing session/check owner.
- **Input:** The check-list request accepted by the check service.
- **Result and effects:** Returns check definitions/selection and relevant current state.
- **Boundary:** Listing checks does not start them.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/checks/tools.rs`](../../../rust/forge/crates/forge-harness/src/checks/tools.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

No parameter fields. Returns a catalog with `configured`, configuration `revision`, optional `snapshot`/`error`, `overrides`, `history`, optional `active_run` and `task_id`, `changed_files`, and `applicability`. It also supplies effective `automatic_checks`/`check_timing` settings and, when available, `preview`, `coverage`, and automatic-run state. The service refreshes observed workspace changes and reads saved check configuration; it does not execute the returned commands. Configuration errors remain in the catalog when a usable catalog can be returned. Storage and change-capture failures can fail the request.

## `session.active.check.override`

Change session/task check selection overrides.

- **Context:** Explicit existing session/check owner.
- **Input:** enabled, auto, and scopes maps as applicable.
- **Result and effects:** Returns the updated check configuration view.
- **Boundary:** Overrides do not rewrite the project's entire check definition.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/checks/tools.rs`](../../../rust/forge/crates/forge-harness/src/checks/tools.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Accepts [CheckOverrides](runtime-schemas.md#checkoverrides): `enabled`, `auto`, and `scopes` maps, each defaulting to empty and keyed by configured check ID. Returns the updated catalog shape documented for [session.active.check.list](#sessionactivechecklist). It replaces temporary overrides for the selected task entry, or the ad hoc conversation when no entry exists. It does not rewrite project check definitions or start a run. Unknown IDs, unsupported file/case scope, an active run, or persistence failure reject the update.

## `session.active.check.status`

Read check-run status.

- **Context:** Explicit existing session/check owner.
- **Input:** The requested run/status selection.
- **Result and effects:** Returns current status/history for the requested run.
- **Boundary:** Running, failed, cancelled, and completed states remain distinct.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/checks/tools.rs`](../../../rust/forge/crates/forge-harness/src/checks/tools.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Requires `run_id` (string). Optional `wait_for_completion` defaults to false; `wait_ms` defaults to zero, or 60000 when completion waiting is requested. Returns the owned [CheckRun](runtime-schemas.md#checkrun), including command states, output paths/preview, and recorded results. Waiting is bounded to 30 seconds for an update or 60 seconds for completion. The response can still report running when that deadline expires. Unknown runs fail instead of returning an empty success. This is read-only and does not rerun a command.

## `session.active.command.apply`

Apply a session command through its typed owner.

- **Context:** Explicit existing session.
- **Input:** operation_id, action, and variant fields. Task actions include goal, plan, execute, attach_plan, fork, replan, pause, resume, clear, and continue. The typed review variants include execute, request_changes, and cancel_plan. Existing configuration/compaction/rollback actions retain their separate service contracts.
- **Result and effects:** Task state commands return their completed receipt. Review variants return their defined snapshot/receipt response. Configuration and execution controls retain their operation lifecycle. Document each surviving action and response variant explicitly rather than assigning one shape to the whole dispatcher.
- **Boundary:** Task commands commit state and pending delivery. Pause commits the task and input controls and retires active execution through the root Stop path. With no live task, pause preserves the task slot rather than failing. Capture revision before preparation and validate task/artifact authority at commit. Configuration and explicit execution controls remain separate from task ownership.
- **Inspected source:** [task/command.rs](../../../rust/forge/crates/forge-harness/src/task/command.rs), [service/task_state.rs](../../../rust/forge/crates/forge-harness/src/service/task_state.rs), and [broker/configuration.rs](../../../rust/forge/crates/forge-harness/src/broker/configuration.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `control`. Recovery: `session_command`.

**Parameter schema:** [SessionAction](native-schemas.md#sessionaction).

**Configuration actions:** [permission, configuration, compaction, and rollback fields](session-command-configuration.md) share this carrier with task actions.

### Contract

Requires `action` and an explicit session. Task actions use [SessionAction](native-schemas.md#sessionaction): `goal`, `plan`, `execute`, `attach_plan`, `fork`, `replan`, `pause`, `resume`, `clear`, `continue`, `request_changes`, and `cancel_plan`. Every variant's fields are in the linked declaration. Configuration actions `permission`, `configure`, `compact`, and `undo` use the separate [configuration contract](session-command-configuration.md).

Supply a stable `operation_id` string. If absent, the service uses `_command.id` when supplied, otherwise generates an identity. Lua preserves that identity across retries; the transport request ID is separate. Optional `display_text` is presentation text. Review commands retain their document and sequence metadata so the same completed command can refresh its original projection. Do not generate new operation identities for retries.

Task commands return `id`, `state: "completed"`, their typed `outcome`, and `command_result` with the command identity, FIFO sequence, revision, and outcome. Review adapters can add their captured plan/document projection. Completion reports the finite owner boundary, not the eventual provider answer. ExecutePlan can complete with `AwaitingInput` while required review decisions remain. Duplicate IDs with identical normalized intent return the retained outcome; conflicting reuse fails.

The owner publishes committed session state and owns collection, preparation, and any exact input dispatch required by the command. Entry commands retain their generated input and finish at their finite dispatch boundary. Pause suspends future input admission and commits the same Stop decision for the task's ongoing work. Empty or terminal task slots remain valid when pausing ordinary chat. Stale source revisions, invalid plan identities/digests, missing artifacts, and invalid transitions fail. Pause, clear, resume, and `plan_accept` require only that the task they captured is still the session's task (`TaskCommand::validate_target`): a stop or a settled turn that advanced its revision while the command waited in the owner FIFO does not refuse them, so a `/goal clear` sent while a turn is stopping applies once the stop settles. Every other task command still requires the exact captured revision. Provider work can continue after command acknowledgement, so observe the originating session rather than treating the callback as final task completion.

## `session.active.command.operation.get`

Read a command operation's outcome from the live session owner.

- **Context:** Explicit existing session.
- **Input:** operation_id.
- **Result and effects:** Returns the stored operation view when present, including id, state, revision, action, and error.
- **Boundary:** Use the operation ID while its owner remains live. After owner replacement, refresh the affected domain state. A task command can be complete while its provider entry is still pending.
- **Inspected source:** [service.rs](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `control`. Recovery: `none`.

### Contract

Requires `operation_id` (string). Returns the retained operation view when the live owner recognizes it, or JSON null otherwise. New owner commands use the same immutable identity for `operation_id` and `_command.id`. Older receipts can have separate identities. The lookup emits no progress and never runs the command.

## `session.active.command.status.get`

Read the recorded outcome of a mutation command.

- **Context:** Explicit existing session.
- **Input:** The command id, distinct from this lookup request's correlation ID.
- **Result and effects:** Returns the command state and its recorded response when completed.
- **Boundary:** Unknown outcomes require inspection rather than blind replay.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Requires `id` (string), the immutable command identity carried in `_command.id` or `operation_id`. An absent record returns `{ "state": "not_admitted" }`. Owner records report `queued`, `active`, `completed`, or `outcome_unknown`, with FIFO sequence and revision. Completed records include the retained outcome and original response; active records can include committed progress. Compatibility transport records can report `running`. The lookup never runs or replays the command. Lua retries the same identity only after `not_admitted`; a terminal unknown outcome releases the UI waiter and retains the original identity for inspection without automatic replay.

## `session.active.compact`

Request compaction of the selected session context.

- **Context:** Lifecycle: explicit target/source where applicable.
- **Input:** The selected session context and supported compaction options.
- **Result and effects:** Returns the resulting session state through the compaction lifecycle.
- **Boundary:** Provider work may be involved and the session ID remains the owner.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

No parameter fields. Requires provider-native compaction support and an existing provider conversation. Returns [BrokerSnapshot](runtime-schemas.md#brokersnapshot) after compaction finishes, saved capability/context metadata is updated, and the compaction lifecycle record is finalized. It publishes timeline changes and `context_compacted` on success. Unsupported providers, absent conversation, provider failure, or persistence failure reject the request; failed attempts remain recorded. Compaction is provider work and must acquire execution admission, so it cannot overlap another root turn.

## `session.active.configure`

Apply session configuration.

- **Context:** Lifecycle: explicit target/source where applicable.
- **Input:** The supported configuration fields, including ask_model where supplied.
- **Result and effects:** Returns updated configuration/session state.
- **Boundary:** Configuration uses coordinator/task boundaries and can require active work to settle.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Accepts the fields of [session command configuration](session-command-configuration.md) directly, including model/effort/context window/service tier, access and approval policy, shell, executor policy, automatic checks, input timeouts, and tool exposure. Omitted fields retain their current value. `validate: true` validates requested model choices against provider discovery. `settings_revision` instead captures an exact saved settings revision and reconciles its desired state; superseded revisions fail. `session_policy: true` saves supported settings to session scope rather than global defaults. A sole `ask_model` field uses the provider-local [AskModel](runtime-schemas.md#askmodel) setting and returns `{ "ask_model": ... }`.

Ordinary configuration returns the saved [HarnessSession](runtime-schemas.md#harnesssession) and publishes `session_configured`. Unsupported capability/model/effort/window/tier, invalid access or timeout values, concurrent settings changes, and provider reconciliation failures are explicit. Configuration can change saved global or session preferences and can require provider cleanup. Use canonical `session.active.command.apply` when the action must coordinate interruption/resumption of active work.

## `session.delete`

Delete an explicitly selected saved session.

- **Context:** The envelope `session_id` identifies the calling session, captured when its picker opens.
- **Input:** `params.session_id` is the distinct saved session to delete. Neither identifier defaults to the active view. The target must differ from the calling session.
- **Result and effects:** Returns the deletion outcome.
- **Boundary:** Deletion is a persistence mutation and must not target the active session implicitly.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

The two session identities have different roles:

| Field | Type and requirement | Meaning |
| --- | --- | --- |
| Envelope `session_id` | Required session ID string | The session whose view initiated deletion. Capture it when opening the picker. |
| `params.session_id` | Required session ID string | The saved session to delete. It must differ from the calling session. |
| Result `deleted` | Session ID string | The deleted local session. |
| Result `provider_session_preserved` | Boolean, `true` on success | The provider's own conversation remains available. |

Deletion closes an idle local controller, releases its lease, and removes the saved session and plan files. Active execution, control work, queued input, agents, checks, and a conflicting lease reject deletion. If deletion fails after closing the controller, the host evicts it. The caller can retry deletion or explicitly resume the saved session. A live document whose controller has closed reports `session_not_active`, which ends its sync retries. On success the picker closes views of the deleted session. After a lost connection, refresh the session list before deciding whether to retry.

For an existing caller `caller` and a distinct idle target `saved`, the complete wire exchange is:

```json
{"id":42,"method":"session.delete","session_id":"caller","params":{"session_id":"saved"}}
```

```json
{"id":42,"result":{"deleted":"saved","provider_session_preserved":true}}
```

The Harness integration case `session_picker_tabs` checks that deletion closes another tab's view of the target. [Harness editor tests](../../../lua/forge/tests/integration/views/harness/harness.test.lua)

## `session.active.document`

Read or operate on a session's native presentation document.

- **Context:** Session lifecycle or explicit existing session.
- **Input:** The presentation operation and its document/view/input fields, including open_diff where selected.
- **Result and effects:** Returns presentation patches, snapshots, or a saved source-diff document.
- **Boundary:** Only the explicit session owns the presentation request.
- **Inspected source:** [`nvim/rust/forge/src/router.rs`](../../../rust/forge/src/router.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

**Operation fields:** [typed discriminator and parameter tables](operation-schemas.md).

### Contract

The `operation` discriminator selects a [PresentationRequest](operation-schemas.md), or `open_diff` with `document` and captured `input` ([DocumentInput](repository-schemas.md#documentinput)). The operation schema specifies every input field, including flattened node requests. Every document/view/target belongs to this explicit session; revisions, sequences, and node generations must come from the current projection. Stale callbacks must not substitute the active buffer's identity.

| Operation | Result and completion boundary |
| --- | --- |
| `open` | [PresentationOpen](runtime-schemas.md#presentationopen): separate status/transcript snapshots, syntax readiness, and startup timings. The indexed transcript opens with all local exchange summaries collapsed, plus live content and any applicable standalone rows. |
| `sync` | [PresentationSync](runtime-schemas.md#presentationsync): status snapshot, syntax readiness, patches, and optional replacement snapshot. A stale replica can require the complete snapshot. |
| `snapshot` | Complete [BufferSnapshot](repository-schemas.md#buffersnapshot) for the selected retained document. |
| `open_view`, `node`, `select_agent` | Empty object after committing the local selection or expansion. An indexed transcript fold reads its addressed content and supplies all direct children through document synchronization. Nested folds load on expansion. |
| `resize` | `{ "updated": true }` after view width and resulting projection are retained. |
| `close`, `close_view` | `{ "closed": true }` after the corresponding local document/view lifecycle ends. |
| `input` | [TranscriptAction](runtime-schemas.md#transcriptaction), or `{ "kind": "diff" }` for a saved diff target. |
| `status_action` | The action captured by the separate status document, after status revision and input-sequence validation. |
| `navigate_prompt` | Navigation result from the captured transcript input and requested direction. |
| `tool_open` | `{ "snapshot": ..., "more": true, "title": ... }` for a new output document. |
| `tool_demand` | [OutputDelivery](runtime-schemas.md#outputdelivery): optional patch and whether more output remains. |
| `tool_export` | `{ "path": ... }` for the open output document's complete snapshot in an OS temporary file. Closing the output document removes the file. |
| `highlight` | Empty object after captured syntax analysis is applied if its document generation is still current. |
| `open_diff` | [SourceDelivery](repository-schemas.md#sourcedelivery) for complete saved diff text. |
| `recap` | `{ "text": ... }` after the session provider summarizes the captured history with the requested model. |
| `session_name` | `{ "text": ... }` from one Utility request. Supply `generation` and omit `opening_exchange_id` for the last 16 exchanges, up to 1,024 characters per opening and reply. Supplying the current first exchange ID selects only its opening. |
| `background_terminals` | Provider terminal inventory, or `{ "supported": false, "reason": ..., "terminal": [] }`. |
| `terminate_terminal` | Empty object after provider termination completes, with an eight-second deadline. |
| `plan_body` | Returns the file body as a document patch with source anchors and annotations. A cached body returns an empty object. |
| `plan_open` | Review snapshot, `saved_source_digest`, `plan_id`, `version`, `path`, `public_only`, annotations, source-edit metadata, and check options. Requested digest/version and optional saved-source digest must match. |
| `plan_view` | Updated plan review presentation for the captured document/view and optional width. |
| `plan_action`, `plan_definition` | The selected review action/navigation result, such as a source target, reference/rename result, projection update, or schema snapshot. These actions retain their captured review identity and do not authorize a later mutation against a different version. |
| `plan_save_annotations` | `{ "saved": true }` after saving annotations against the captured source digest. |
| `plan_close` | Empty object after cancelling and collecting the review document's admitted local work. |

Document rendering and input projection do not mutate repository source. Provider generation/terminal operations and local tool-output export have the effects described above. Request completion is separate from future transcript events or previously admitted provider work. Invalid operation fields, closed documents, stale identity/revision/sequence, unavailable source/analysis/provider capability, and I/O failures remain explicit. Buffer patches require matching document and base revision; retain the prior usable view when validation fails.

## `session.status.question.list`

List inline Status question links for the explicit session. Pass `workspace`
and `base` to select the worktree and base commit. The result is an array of
links in submission order, without exchange answers.

## `session.transcript.get`

Read the explicit session's committed transcript at the supplied `width`.
The response carries a flattened [BufferSnapshot](repository-schemas.md#buffersnapshot),
the saved `session`, the effective `show_transcript_guides`, `show_exchange_timestamps`,
and `show_sticky_prompt` settings, and a
`target` array of saved detail addresses. The host captures these rows in one
history snapshot. An existing session can return an empty block array.

## `session.transcript.detail.get`

Pass the width and a `target` from the saved transcript or an earlier detail
response. A target carries the block identity, the expected saved version,
and the section or body address. Send a body target back unchanged so its
captured text prefix can be rendered with the next byte range. The host checks the target's visibility and
version in the same read transaction. A successful detail returns
`status: "ok"`, `block_id`, replacement `block` rows, and their available
`target` addresses. A removed or changed target returns `status: "missing"`
or `status: "changed"` with its block identity. Lua applies the replacement
to the matching open fold or page request.

## `session.active.status.question.save`

Record a link after the session accepts a Status question. Pass `scope`
(`workspace` and `base`), `path`, the raw change row `anchor`, `input_id`,
`body`, `context`, `excerpt`, and optional `parent_id` (the parent input ID).
Repeating a save for the same scope and input leaves the original link intact.

## `session.exchange.answer.get`

Read the current root exchange opened by an input submitted to this session.

- **Context:** Explicit existing session.
- **Input:** `input_id`, the nonempty ID of the queued input.
- **Result:** JSON null until the input owns an exchange. An exchange reports
  `exchange_id`, `state`, model settings, `activity`, and any visible
  `reasoning_summary`. `activity` reports the accumulated `elapsed_ms`, the epoch
  `running_since_ms` (null when paused or settled), and `successful_tools` and
  `total_tools`. A completed exchange includes its completed assistant response text
  in `answer`. A failed exchange can include a diagnostic in `failure`.
- **Boundary:** Reads committed exchange metadata without holding the execution
  permit or loading tool output. Rolled-back and superseded exchanges are excluded.

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

## `session.exchange.list`

List exchanges available for review.

- **Context:** Explicit saved session.
- **Input:** An empty parameter object.
- **Result and effects:** Returns the exchange-review inventory. Each row includes
  active exchange time as `elapsed_ms`. When it has a readable, completed checkpoint
  comparison, it includes `edits` with `file_count`, `additions`, and `deletions`.
  Each row uses the durable exchange ID.
- **Boundary:** Listing does not roll back or resume an exchange.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

No parameter fields. Returns the selected session's saved exchange metadata as an array. A current, finished exchange that a conversation rollback cannot rewind to also carries `rollback_unavailable`, the refusal text a rollback to it would return: the provider cannot rewind at all, an earlier retained interaction ran provider turns that reported no checkpoint, or the provider rewinds only to a recorded checkpoint and nothing before the exchange recorded one. A parked exchange, which a paused task holds open with no turn running, keeps `state: "running"` and also carries `paused: true`. Empty history returns `[]`. This call does not load full tool-output bodies, resume exchanges, mutate task selection, or invoke a provider. No progress is emitted. Timeline presentation remains owned by `session.active.document`.

## `session.fork.turn.list`

Read the final completed turn of each finished exchange in transcript order, including inherited exchanges through each fork point. Each row includes the exchange ID, final turn ID, and any `fork_unavailable` refusal. Pass both IDs to `session.fork` in the same session. The host resolves the owner and rechecks the boundary during admission.

## `session.active.exchange.recovery`

Inspect or resolve retained exchange recovery state.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** An optional supported recovery action such as undo.
- **Result and effects:** Returns recovery state or the action's result.
- **Boundary:** Recovery must preserve newer edits and report conflicts.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Accepts `action`, defaulting to `status`. Status is a read that takes no execution permit, so it answers while a turn runs. It returns null when no restore journal exists, otherwise `{ "pending": ..., "applying": ..., "applied": ..., "files": ... }`: `pending` is true only for a restore that stopped part-way and needs recovery, and `applying` is true while a restore of this session is still running in the host. The snapshot's `restore_recovery` follows `pending`. `continue` requires an incomplete journal and settled exchange tree, resumes filesystem restoration, and returns `{ "restored": true }` after finalization. `undo` creates a reverse restore preview and returns the same preview-summary shape as rollback preparation; it does not apply that preview. Unknown actions, missing journals, changed workspace state, and I/O failures are explicit. This recovers workspace restore, not provider or GitHub mutation delivery.

## `session.active.exchange.rollback.apply`

Apply a prepared rollback.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** preview_id.
- **Result and effects:** Returns the rollback result.
- **Boundary:** Applying mutates repository/workflow state and must validate the captured preview.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Accepts `scope`, defaulting to `workspace`. Workspace mode requires the captured `preview_id`, revalidates workspace identity, Git HEAD, current file content, and exchange history, then applies the restore and finalizes conversation rollback. Returns `{ "restored": true }`. Conversation mode requires `exchange_id` and captured `latest_exchange_id`, changes conversation history without restoring files, and returns `{ "restored": true, "scope": "conversation" }`. Both modes collect active execution first and leave a surviving task paused. Both modes rewind the provider conversation natively; a provider without `native_conversation_rewind`, a retained exchange with provider turns that reported no checkpoint, or a provider declaring `conversation_rewind_requires_checkpoint` with no retained checkpoint, or a provider declaring `conversation_rewind_stops_at_compaction` whose retained checkpoint precedes a recorded compaction, rejects the rollback before any change, and `session.exchange.list` names the same refusal in `rollback_unavailable`. A task whose start exchange is rolled back is cleared without a finish row; a task started before the retained history ends is kept and paused. Task and compaction notices owned by a rolled-back exchange leave the transcript with that exchange. Both require settled exchange trees and no active children. A partial filesystem restore retains a journal and requires recovery before new workspace work. Stale previews, conflicts, unavailable checkpoints, and I/O failures remain errors.

## `session.active.exchange.rollback.prepare`

Capture a rollback preview for an exchange.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** exchange_id.
- **Result and effects:** Returns a preview identity and rollback information.
- **Boundary:** Preparation does not apply the rollback.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Requires `exchange_id` in the current session. Collects active execution first, as applying does, so a running or paused turn is stopped and its task left paused before the preview reads history. Resolves its checkpoint owner, requires settled target-and-later exchange trees, rejects a target whose conversation rewind is unavailable, verifies that the target is still in current workspace history, and prepares a durable restore preview. Returns `preview_id`, total `files`, `warning_count`, first `warnings` page, and optional `next_offset`. Preparation reads current workspace/checkpoints and saves the preview but does not restore files. Missing Git/checkpoints, active child work, unresolved restore recovery, or I/O failure rejects preparation.

Preparation reports `rollback_missing_closing_checkpoint` when the rollback
depends on a current exchange with a baseline and no closing checkpoint. A
host that exits before committing that checkpoint leaves the workspace
evidence incomplete.

## `session.active.exchange.rollback.preview`

Read another page of a captured rollback preview.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** preview_id and offset.
- **Result and effects:** Returns the requested preview page.
- **Boundary:** Use the existing preview identity rather than recapturing unrelated state.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Requires `preview_id`; optional `offset` defaults to zero. Returns the retained preview's ID, total file/warning counts, a warning page, and `next_offset` when more warnings remain. The preview belongs to this session and must exist. This is a read-only page lookup and does not apply the restore. Follow offsets to retain every warning rather than treating the first page as complete.

## `session.fork`

Create a new session from an explicitly selected source session.

- **Context:** Lifecycle: explicit target/source where applicable.
- **Input:** Source session and supported fork parameters.
- **Result and effects:** Returns the fork result/new session identity through the coordinator.
- **Boundary:** Provider-fork readiness and failure belong to the fork lifecycle.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Accepts optional source `session_id`, `name`, and `aside` in parameters, with required outer source-session context. The source must use the configured backend and support native fork. With `aside: true`, the child's snapshot includes `session.aside`, its primary agent receives the `<aside>` standing section, the session-history tools, and `origin_message`. Returns a child [BrokerSnapshot](runtime-schemas.md#brokersnapshot) with `fork_performance` containing `total_ms`, phase timings, and `provider_pending`. The host durably creates the child with its origin and fork state before the provider-native fork finishes. A `session_created` event identifies the child. Later provider-fork events resolve its readiness gate. Child provider work waits for that gate and can fail independently of the initial response. The child starts with an empty task slot and uses the source provider.

A tip fork or aside selects the newest completed local turn with a native checkpoint. A running source keeps running. If the provider cannot rewind past a later compaction, the host refuses the fork. Running child agents only block a provider continuation (`session.new` with `fork: true`).

Before an ordinary fork records a local checkpoint, another ordinary fork can reuse its pinned source turn, even during native preparation. If the original checkpoint is unavailable or the copy needs to preserve an aside's immediate origin, the host can copy an already prepared conversation while it is idle. A source with no native history starts the child on a fresh provider conversation with `provider_pending: false`.

A child saved by an earlier host in `waiting_for_turn` still resumes when its pinned turn commits, and reports `boundary_unavailable` if that turn cannot supply a native checkpoint. The next provider-bound request retries a failed native fork.

Pass both `exchange_id` and `turn_id` from `session.fork.turn.list` for an exact
historical boundary. Both IDs are decimal strings. The host checks that the
turn belongs to the selected exchange in the source's visible history and that
the provider can fork at that point. For an inherited exchange, the child uses
the issuing session's settings. A completed native fork supplies its own
conversation and the original turn's checkpoint ID, even after the original
chat rolls back. The first provider attempt and any retry use the same checkpoint.

The child transcript starts with the completed ancestral exchanges through the
selected boundary, oldest first, followed by the child's own exchanges. An
exchange still open at the boundary stays omitted even if it finishes later in
the source. Source undo after the fork and source deletion leave inherited
exchanges available to the child until the child is deleted.

## `session.active.goal.clear`

Apply Clear to the session task slot through the retained goal alias.

- **Context:** Explicit existing session.
- **Input:** operation_id when supplied.
- **Result and effects:** Returns the completed command receipt. Retires owned questions and records the cleared task outcome. A turn the clear collected leaves its exchange parked, and the command closes that exchange as cancelled before it answers, so the `cleared` row and the settled heading are present in the reply's state; `HarnessBroker::owner_close_orphaned_parked_exchange` runs after the task commit releases its history writer lease, because the close takes leases of its own.
- **Boundary:** Does not declare the objective achieved. Preserve the shared task command contract and response variant.
- **Inspected source:** [task/command.rs](../../../rust/forge/crates/forge-harness/src/task/command.rs), [service/task_state.rs](../../../rust/forge/crates/forge-harness/src/service/task_state.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

No action-specific fields. Supply optional `operation_id` for reliable recovery. This is the `action = "clear"` form of [session.active.command.apply](#sessionactivecommandapply), returning its transition receipt. It clears the selected live task through the task owner without deleting historical exchanges. Running work is collected like other task controls, and Clear closes the exchange that collection parked because no later admission will. It inherits canonical persistence, validation, and replay semantics and emits no request-progress stream.

## `session.active.goal.pause`

Apply Pause to the session task slot through the retained goal alias.

- **Context:** Explicit existing session.
- **Input:** operation_id when supplied.
- **Result and effects:** Returns the completed command receipt while preserving task input and questions.
- **Boundary:** Pauses a live task, suspends queued input, and stops its execution through the shared command owner. With no live task, the task slot remains unchanged. Preserve the shared task command contract and response variant.
- **Inspected source:** [task/command.rs](../../../rust/forge/crates/forge-harness/src/task/command.rs), [service/task_state.rs](../../../rust/forge/crates/forge-harness/src/service/task_state.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

No action-specific fields. Supply optional `operation_id` for reliable recovery. This is the `action = "pause"` form of [session.active.command.apply](#sessionactivecommandapply), returning its transition receipt. It pauses the live task, suspends queued input admission, and stops its current execution. A terminal task slot preserves its state. It emits the canonical session/task events and no request progress.

## `session.active.goal.resume`

Resume the session task through the retained goal alias.

- **Context:** Explicit existing session.
- **Input:** operation_id when supplied and optional message/text and existing resume metadata.
- **Result and effects:** Returns the command receipt. The controller prepares any required pending entry for later delivery.
- **Boundary:** Resume does not start a provider inline or turn configuration changes into task resumption. Preserve the shared task command contract and response variant.
- **Inspected source:** [task/command.rs](../../../rust/forge/crates/forge-harness/src/task/command.rs), [service/task_state.rs](../../../rust/forge/crates/forge-harness/src/service/task_state.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Accepts [ResumeRequest](native-schemas.md#resumerequest): optional `message` (`text` alias), `lifecycle`, and `continuation`, plus optional stable `operation_id`. This is the `action = "resume"` form of [session.active.command.apply](#sessionactivecommandapply). It validates the current paused/recoverable task, commits its resumed state, and lets the input coordinator deliver eligible work. The receipt precedes completion of provider work. It emits no request progress and does not silently select another task or session.

## `session.active.goal.set`

Install a Goal task through the shared command boundary.

- **Context:** Explicit existing session.
- **Input:** objective, normalized to text, and operation_id when supplied.
- **Result and effects:** Returns the completed command receipt. Commits the Goal and its pending entry, selecting native support through shared preparation.
- **Boundary:** The coordinator delivers the entry. An active turn is preserved, with provider capabilities deciding steering versus a later turn. Preserve the shared task command contract and response variant.
- **Inspected source:** [task/command.rs](../../../rust/forge/crates/forge-harness/src/task/command.rs), [service/task_state.rs](../../../rust/forge/crates/forge-harness/src/service/task_state.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Requires nonblank `text` (string); `objective` is accepted when text is absent. Optional `operation_id` is a stable mutation identity, and optional `display_text` controls presentation. This is the `action = "goal"` form of [session.active.command.apply](#sessionactivecommandapply) and inherits its receipt, persistence, event ordering, and recovery contract. It selects the session-level task and queues its start prompt. During active work the owning command first collects that work, so the running provider turn ends as interrupted before the task commits, and the start prompt then begins a new exchange. When idle it begins a new exchange through input delivery. It emits no request-progress stream.

## `session.active.health.get`

Check whether the selected session coordinator is responsive.

- **Context:** Explicit existing session.
- **Input:** An empty parameter object.
- **Result and effects:** Returns session_id and responsive status.
- **Boundary:** Responsiveness is not proof that the provider is idle or available.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `control`. Recovery: `none`.

### Contract

No parameter fields. Returns `{ "session_id": "…", "responsive": true }` after resolving the explicit session and checking that it is not closing. This tests the session service, not provider/network health. It uses the control-response channel and emits no progress, provider prompt, or mutation.

## `session.initialize`

Initialize the shared runtime and explicitly create or resume the requested session.

- **Context:** Session lifecycle or explicit existing session.
- **Input:** Storage and configuration paths, workspace, client ID, provider launch configuration, model and effort options, and optional session ID or new-session name.
- **Result and effects:** Returns the initial session snapshot, including session.id.
- **Boundary:** The cleanup must distinguish runtime readiness from implicit default-session creation.
- **Inspected source:** [`nvim/rust/forge/src/router.rs`](../../../rust/forge/src/router.rs).

**Transport:** Session ID forbidden. Readiness: `runtime`. Admission: `control`. Recovery: `none`.

**Parameter schema:** [InitializeRequest](native-schemas.md#initializerequest).

### Contract

Accepts [InitializeRequest](runtime-schemas.md#initializerequest) with `data_root`, `workspace`, `client_id`, and a provider launch descriptor. Optional fields include a saved session ID, new-session name, configuration and permission paths, background identity, and provider launch map. `model` defaults to `default`, `effort` to `medium`, and `goal_max_turns` to 20. The method uses its parameters to establish ownership and takes no envelope session ID. The additional boolean `services_only` defaults to false.

Normal initialization returns [BrokerSnapshot](runtime-schemas.md#brokersnapshot) for the created/resumed session, including its stable ID and runtime epoch. Services-only initialization returns `initialized: true` and optional startup timing without selecting or creating a session. Repeating services initialization requires the same workspace/data root. Normal initialization after services-only initialization keeps the existing registry and every controller in it: selecting a session that registry already owns, explicitly or as the default latest session, adopts its live controller rather than reporting a lease conflict with the host's own lock. Runtime mismatch, provider/configuration failure, and session lease conflicts are explicit. Initialization does not run a user prompt and does not wait for the provider's model list: after the response, the host checks the session's inherited model, thinking, context, and speed against the catalog in the background, publishes `session_configured` when it corrects a value the catalog does not offer, and publishes a `provider_event` error when the saved model is missing from the catalog. A configuration committed before the catalog answers wins over the late correction. Do not use the old host-handshake name for this operation.

## `session.active.input.apply`

Apply an input or queue lifecycle operation.

- **Context:** Explicit existing session.
- **Input:** Operation id, action, control_revision, and optional after_control ordering identity.
- **Result and effects:** Ordinary input operations return input changes and acknowledgements. A submitted User message containing recognized task syntax normalizes to the corresponding command response before queue/provider admission.
- **Boundary:** Preserve operation identity through retry and honor entry/control revisions. Committed queue edits are parsed again before delivery, using the stable message/revision command identity. TaskEntry and TaskContinuation instructions remain literal internal input and cannot be forged through this public endpoint.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Accepts [InputOperation](runtime-schemas.md#inputoperation): nonempty `id`, integer `control_revision` defaulting to zero, optional string `after_control`, and a required tagged [InputAction](runtime-schemas.md#inputaction). The seven action variants are `submit`, `retry`, `resume`, `reserve`, `status::commit`, `release`, and `remove`. Their exact fields and nested message/edit types are in the linked declarations.

`submit` accepts user-purpose input only. It requires a new nonempty message identity and nonblank text unless model configuration is present. `intent` is `auto` or `queue`. Client configuration can select only `model`, `effort`, `service_tier`, and `context_window`. Harness alone generates task-entry and task-continuation purposes. `reserve` captures a message revision for editing, `status::commit` validates every edit before changing the queue, and `release` drops that reservation from every message it holds, or with `id` from that message alone. `remove` and `retry` require the captured editable revision. A `retry` also resumes a paused queue, because it asks to send the message now. `resume` requires the current control revision.

For a ForgeStatus request, submit the literal user text and a top-level `target`
with `owner: "status_diff"`, `action: "ask"` or `"request_changes"`, and `context`.
Context carries `location`, file-grouped diff rows with old and new coordinates
in `excerpt`, optional selected discussion text in `quote`, and `thread` entries
with an earlier `request` and an array of `replies`.
Harness queues the request, chooses the instruction from the action, and sends
the context as data. The target grants no additional access.

A clarification uses the same `submit` operation with a top-level `target`.
For independent questions, supply `{ "owner": "question", "question_id": "...", "revision": 1 }`.
For planning, exchange, or review questions, supply `owner` (`plan`, `interaction`,
or `plan_review`), source `id`, `set_id`, positive `revision`, and `question_id`.
The caller still submits user-purpose text; the owner validates the target and
records the scoped clarification purpose. The same input identity and command
receipt survive retries. Delivery revalidates the captured question revision.
Review clarification preserves answers and approval evidence and never executes
the plan; execution requires a later explicit execute or continue command.

For a submitted message, the submitting connection receives `input_received` after the owner admits the command and hands it to the exchange driver. The receipt contains the operation ID, input ID, and sequence within that owner. The driver can apply the input later, including reporting a rejection.
The editor uses this event to refresh the host's status document. The document
combines admitted submits and applied input using the same message identity.

Returns [InputUpdate](runtime-schemas.md#inputupdate). Inspect its optional `error` even when the transport succeeded. Successful admission publishes `input_changed` before the final response and wakes the input worker afterward. The worker may later publish delivering, accepted, or failed with the observed error. The provider acknowledges acceptance separately.

Within one live owner, reusing an operation ID with identical data returns its result and current snapshot. Different data with that ID fails. An explicit retry creates a fresh send attempt and reuses the authored prompt ID. A new owner starts with an empty user queue. Authored text and ordered file paths remain available through prompt recall.

Submit attachments as an ordered array of source path strings. Paths relative to the owning workspace resolve at admission. The provider reads the current file at handoff. A missing or unreadable source leaves the draft available for correction in the live queue.

## `session.active.input.get`

Read the authoritative composer/input state.

- **Context:** Explicit existing session.
- **Input:** An empty parameter object.
- **Result and effects:** Returns the current input snapshot and revisions.
- **Boundary:** The caller reconciles it with locally pending edits.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

No parameter fields. Returns [InputSnapshot](runtime-schemas.md#inputsnapshot) plus boolean `execution_busy`. An empty `messages` array means no queued input. `revision` orders queue snapshots, while `control_revision` and `control_operation_id` identify suspend/resume control. No provider invocation or mutation occurs. Subscription updates can follow immediately, so apply this snapshot only to its captured session and merge by revision.

## `session.active.input.operation.get`

Read the outcome of an identified input operation.

- **Context:** Explicit existing session.
- **Input:** The input operation id.
- **Result and effects:** Returns the retained operation outcome when available.
- **Boundary:** Absence is not proof that an external mutation succeeded.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Requires `id` (string), the original input operation identity. Returns [InputUpdate](runtime-schemas.md#inputupdate) or JSON null when the current queue owner has no such operation. A found update includes the current snapshot so an editor can reconnect to the same owner after losing a response.

## `session.active.input.timeout.configure`

Update session input/approval timeout policy.

- **Context:** Explicit existing session.
- **Input:** The timeout settings accepted by the coordinator.
- **Result and effects:** Returns the resulting configuration/state.
- **Boundary:** This changes policy and does not imply an immediate timeout event.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Accepts a nonempty object containing `approval_timeout`, `tool_timeout`, or both. Each supplied value is [InputTimeout](runtime-schemas.md#inputtimeout): integer `amount` and `unit` equal to `"s"`, `"m"`, or `"h"`. Zero disables approval expiry, but `tool_timeout` requires a positive amount. Omitted fields retain their saved setting. Null, unknown fields, and durations outside the platform timer range fail.

Returns both effective timeout values. This saves the supplied fields in global settings, then updates this session's permission coordinator for approval expiry. It can run during provider work without submitting a prompt. Provider turns and check subprocesses capture the tool policy when starting; existing deadlines retain their captured timer state.

## `session.list`

List persisted sessions according to the requested selection.

- **Context:** Lifecycle: explicit target/source where applicable.
- **Input:** scope and workspace filters used by the session picker.
- **Result and effects:** Returns session records including their IDs.
- **Boundary:** Discovery must work without implicitly selecting a session.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Session ID forbidden. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Accepts optional `scope` (`"repo"` by default or `"all"`) and optional `workspace` (path string, defaulting to the initialized workspace). Unknown scopes fail. The service canonicalizes the workspace and returns an array of [HarnessSession](runtime-schemas.md#harnesssession) records with an additional boolean `active`, excluding background conversations. `active` indicates a loaded controller in the current Forge host, including sessions whose editor views are hidden; it does not indicate ongoing execution or ownership in another host. This flag is computed for each list request and is not persisted. An empty array is valid. Shared initialization suffices and no existing session, provider invocation, or lease acquisition is required. Listing and previewing saved history do not activate its controller.

Each list row also carries `artifact_count`, the number of available plan artifacts,
and the saved `pinned` and `archived` flags. Both scopes include archived
sessions. The picker selects which group to display.
`last_activity_at_ms` is the Unix timestamp in milliseconds of the latest
exchange closure, or of session creation if no exchange has closed.

## `session.archive.set`

Send `session_id` and the boolean `archived` in the parameters. Omit the
session ID from the envelope. The host accepts saved conversations and inline
discussions with a confirmed opening. It returns the saved `archived` flag
without loading the controller or stopping a turn. Restoring a session makes
its agent-only cards visible again. Use [thread.archive](#threadarchive)
to stop and archive directly from a card.

## `session.pin.set`

Pin or unpin a saved conversation without loading it or contacting its provider.

**Transport:** Session ID forbidden in the request envelope. Readiness: `runtime`.
Admission: `ordinary`. Recovery: `none`.

Accepts `params.session_id` (the target conversation ID) and `params.pinned`
(boolean). Returns `{"pinned": true}` or `{"pinned": false}` after saving the
preference. Unknown targets and internal conversations fail.

## `session.active.lsp.analyze`

Perform the authorized semantic analysis supported by the LSP service.

- **Context:** Explicit existing session.
- **Input:** id, path, source text, and optional source_offset/source_total supplied together.
- **Result and effects:** Returns analysis/transfer progress for that source part.
- **Boundary:** A partial source transfer requires both offset and total; malformed or missing fields fail explicitly.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Requires `id` (pending editor-request string), `path` (source path string), and `source` (UTF-8 text). Optional `source_offset` and `source_total` are nonnegative byte counts and must appear together. Without them, the call analyzes the whole text. Chunked upload starts at offset zero and each later chunk must match the same path/total and the current accumulated byte count. Empty chunks are valid only for a zero-byte source. Incomplete upload returns `{ "pending": true }`.

Completion returns `declarations` and boolean `complete`. Each declaration includes name, kind, signature, visibility, line/column, start/end lines, parent/depth, and precise range start/end positions. Structural analysis supports Rust, TypeScript, TSX, JavaScript, and Lua. Authorization runs before analysis. Missing or wrong-session requests, revoked scope, malformed upload offsets, unsupported language, and syntax-worker failures are explicit. The analysis has a ten-second worker deadline and periodically rechecks request cancellation. It reads submitted source without writing files, invoking a provider, or emitting request progress.

## `session.active.lsp.authorize`

Authorize a language-server query for the selected workspace/session.

- **Context:** Explicit existing session.
- **Input:** id identifying the LSP bridge request, and paths to authorize.
- **Result and effects:** Returns authorization for the bridge request's selected source paths.
- **Boundary:** Authorization is distinct from performing a project mutation.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Requires `id` (string) for a pending editor LSP request and `paths` (array of path strings). Returns an object mapping each supplied path to a boolean authorization result. Relative paths resolve within the captured request workspace. The service evaluates the request's retained read policy before the editor reads source bytes. Denial of one path returns false for that path; missing/expired request, wrong session, cancelled scope, or changed LSP configuration fails the call. No provider prompt, write, or request progress occurs. Approval applies only to this active request scope.

## `session.active.lsp.respond`

Return a language-server result requested by the Rust host.

- **Context:** Explicit existing session.
- **Input:** Request id, result, and optional failure.
- **Result and effects:** Acknowledges the returned result.
- **Boundary:** Use the LSP bridge request ID, not an unrelated wire request ID.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Requires `id` (string) for a pending editor request. Supply `result` in the request's typed LSP response shape, or `failure` (string) to settle it as failed. The service validates session/scope ownership, removes exactly that pending request, and returns `{ "accepted": true }`. A malformed result settles the waiting operation as an invalid editor response. A missing/previously settled request or wrong session fails explicitly. This is completion of existing editor work, not a new provider prompt, file write, or request-progress stream.

## `session.new`

Create a new session using explicit creation/inheritance context.

- **Context:** Lifecycle: explicit target/source where applicable.
- **Input:** Creation fields such as name, with any source session provided explicitly.
- **Result and effects:** Returns a snapshot containing the new session and its ID.
- **Boundary:** Creation must not require the caller to already own the new ID.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Optional explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Accepts optional `name`, `source_session_id`, and `provider`. When both source and outer session context are supplied they must match. The provider defaults to the source session's provider, or to the startup choice when no source is supplied. An explicit different provider uses its own model defaults and inherits the source's access and approval policy. Every new session starts with fresh provider history and no active task.

Pass `fork: true` with an explicit source and a different provider to continue
on that provider. The new transcript starts with the source's completed
ancestral exchanges in order, bounded by the source turn saved at creation
(or the creation timestamp for older continuations without a saved turn).
The first prompt to the destination provider carries a one-time handoff.

Pass `wait_for_provider: true` to wait for provider readiness and receive an open failure in the request. On success, the host returns [BrokerSnapshot](runtime-schemas.md#brokersnapshot) and publishes `session_created` with the new identity. Use the returned `session.id` for subsequent requests. Unknown providers, missing sources, and storage or lease failures fail the request.

## `session.active.permission.set`

Apply the selected session's permission/access change.

- **Context:** Explicit existing session.
- **Input:** Permission intent fields accepted by the configuration service, with operation identity where supplied.
- **Result and effects:** Returns the transition result.
- **Boundary:** The service routes this through the separate configuration command path. Permission changes must preserve the complete active task and cannot resume it implicitly.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Accepts `change` ([PermissionChange](native-schemas.md#permissionchange)), optional `resume` (false by default), and a stable `operation_id` for reconciliation. It routes through the canonical `permission` action of [session.active.command.apply](#sessionactivecommandapply), returning that action's durable receipt. Omission generates an identity from the session and transport request ID, which cannot identify a later retry using a new request ID. The permission change is captured before admission, applied to this session, and optionally reserves resumed work. Invalid modes/paths, stale operation identity, or persistence failures are explicit. A completed receipt proves the state transition, not completion of any resumed provider work.

## `session.active.plan.accept`

Install Implement from the reviewed Plan artifact.

- **Context:** Explicit existing session.
- **Input:** plan_id, reviewed digest, saved_source_digest, approval_mode, plan_executor/executor, plan_compact/compact, comment, annotations, and operation_id as accepted by ExecuteSelection.
- **Result and effects:** Returns a session snapshot with `command_result`. Commits the execution task and required artifact effects.
- **Boundary:** Validate the reviewed identity and digests before installing the task. A successful command does not certify implementation completion.
- **Inspected source:** [task/command.rs](../../../rust/forge/crates/forge-harness/src/task/command.rs), [service/task_state.rs](../../../rust/forge/crates/forge-harness/src/service/task_state.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Accepts [ExecuteSelection](native-schemas.md#executeselection), including optional captured `plan_id`, `digest`, `saved_source_digest`, approval mode, executor/compaction controls, and comment. The special plan ID `last` is normalized to omitted selection. Supply a stable `operation_id` for retries. This is the `action = "execute"` form of [session.active.command.apply](#sessionactivecommandapply), defaulting to a snapshot response with `command_result`.

If planning is active, the response acknowledges the recorded decision, not an installed Implement task. The owning exchange can apply it only at normal close, after checking the reviewed revision and sources again. Stop does not start implementation. When idle, acceptance can install the task immediately. Repeating the same decision does not start execution twice. A different revision or execution choice does not reuse that decision.

Inline `annotations` are decoded as typed review ranges and validated against the
captured source before preparing revision files. Nonempty feedback starts revision
work with the selected execution choices retained; it does not mark the current
plan accepted or start implementation. Direct execute requests can carry this
feedback through the same execute command.

ExecutePlan completes with `AwaitingInput` when required review decisions remain.
It commits revision-scoped questions and releases the command slot without
starting execution. Answering questions does not approve the plan: a new execute
or target-validated ContinueWorkflow command revalidates the reviewed revision,
question set, and saved answers before dispatch. A retry of the same operation
returns its retained result without duplicating questions or execution.

Closing or reopening review and question windows changes only local UI state.
The retired `session.plan.acceptance.begin` and `session.plan.acceptance.cancel`
methods, and `begin_acceptance` / `complete_acceptance` task actions, are
unsupported. Historical acceptance events and receipts remain readable.

## `session.active.plan.cancel`

Cancel the owned Plan workflow or its independent revision review.

- **Context:** Explicit existing session.
- **Input:** PlanReviewRequest fields and operation_id when supplied.
- **Result and effects:** Returns a session snapshot with task_operation for the main-task command. Finalizes an owned settled waiting exchange when applicable.
- **Boundary:** Do not finalize an active provider exchange. Preserve the independent revision-review branch and its response contract. Preserve the shared task command contract and response variant.
- **Inspected source:** [task/command.rs](../../../rust/forge/crates/forge-harness/src/task/command.rs), [service/task_state.rs](../../../rust/forge/crates/forge-harness/src/service/task_state.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Accepts [PlanReviewRequest](native-schemas.md#planreviewrequest) and optional stable `operation_id`. This is `action = "cancel_plan"` in [session.active.command.apply](#sessionactivecommandapply), defaulting to a snapshot response. It cancels the identified planning lifecycle while retaining its historical records. It inherits atomic state/receipt persistence and duplicate-ID recovery. Mismatched current plan or review identity fails rather than cancelling another plan.

## `session.active.plan.changes.request`

Commit requested Plan changes and any pending revision entry.

- **Context:** Explicit existing session.
- **Input:** PlanReviewRequest fields, including captured plan/digests, comment, annotations, and operation_id when supplied.
- **Result and effects:** Returns a session snapshot with task_operation for the main-task command. The coordinator later delivers required provider input.
- **Boundary:** Preserve captured review/version validation and independent revision-review routing. The command itself does not cancel or run the provider. Preserve the shared task command contract and response variant.
- **Inspected source:** [task/command.rs](../../../rust/forge/crates/forge-harness/src/task/command.rs), [service/task_state.rs](../../../rust/forge/crates/forge-harness/src/service/task_state.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Accepts [PlanReviewRequest](native-schemas.md#planreviewrequest): captured plan/digests, optional comment and annotations, approval mode, and optional stable `operation_id`. This is `action = "request_changes"` in [session.active.command.apply](#sessionactivecommandapply), defaulting to a snapshot response. It validates the captured review and commits requested revision work. Provider revision runs afterward through input delivery. Stale review data, unavailable artifacts, or incompatible task state fail. Preserve the operation identity across an uncertain response.

## `session.active.plan.check.update`

Update the reviewed plan's selected checks.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** The plan check-selection update.
- **Result and effects:** Returns the updated plan and selection state.
- **Boundary:** This does not execute the checks.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service/task_state.rs`](../../../rust/forge/crates/forge-harness/src/service/task_state.rs) and [`nvim/rust/forge/crates/forge-harness/src/broker/acceptance.rs`](../../../rust/forge/crates/forge-harness/src/broker/acceptance.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Requires `plan_id`, current review `digest`, `expected_version`, and `enabled` (check-ID to boolean map). Optional `tests` is an array of [PlanTestSelection](runtime-schemas.md#plantestselection) to remove. Only a plan awaiting review in this session can change. It updates the saved version/digest and clears pending acceptance. The service routes the edit to the task command owner as `TaskCommand::EditPlan`, and `BrokerObserver::prepare_owner_plan_edit` appends it to the plan's `manual_changes`, which the review-delivery record and the retirement at the next model revision read; the broker refuses this method when it is dispatched to it directly. Returns `{ "plan": ..., "review_reload_required": true }`; when the request carries the open review document, the response carries the refreshed `review` instead of `review_reload_required`, or `review_error` when the edit committed but the review could not refresh. No dedicated session event follows. Stale digest/version, invalid selections, or persistence/validation failure rejects the edit. It does not run the selected checks.

## `session.plan.declaration.get`

Resolve a source declaration referenced by a plan.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** The plan/declaration navigation target.
- **Result and effects:** Returns declaration/navigation data.
- **Boundary:** Generated plan coordinates must resolve against the recorded source identity.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Requires `plan_id`, `path`, and submitted `revision` (unsigned 32-bit integer). `baseline` and `document` default to false. For declarations, `path` selects the baseline or proposed source at that revision. With `document: true`, `path` selects a review section by title. Use `Overview` to read the full submitted overview Markdown. Older revisions expose their saved section titles. Returns `{ "text": ..., "path": ..., "revision": ..., "baseline": ... }`. The call is read-only and leaves the plan task's selection and execution state intact. The call fails for a wrong session, missing revision, missing design, or unknown path.

## `session.active.plan.entity.rename`

Rename an entity in the reviewed plan model.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** The captured entity and replacement-name payload.
- **Result and effects:** Returns the updated plan projection and revision.
- **Boundary:** Validate the current plan/source identity and preserve unrelated draft content.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service/task_state.rs`](../../../rust/forge/crates/forge-harness/src/service/task_state.rs) and [`nvim/rust/forge/crates/forge-harness/src/broker/acceptance.rs`](../../../rust/forge/crates/forge-harness/src/broker/acceptance.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Requires `plan_id` and nonempty new `name`. Supply either `symbol` for a declaration identity or `entity_name` for a planned added entity. A symbol rename requires current `expected_version`; optional `digest` validates the reviewed and working content. It updates the saved version/digest and clears pending acceptance. The service routes the edit to the task command owner as `TaskCommand::EditPlan`, and `BrokerObserver::prepare_owner_plan_edit` appends it to the plan's `manual_changes`, which the review-delivery record and the retirement at the next model revision read; the broker refuses this method when it is dispatched to it directly. Returns `{ "plan": ..., "review_reload_required": true }`; when the request carries the open review document, the response carries the refreshed `review` instead of `review_reload_required`, or `review_error` when the edit committed but the review could not refresh. No dedicated session event follows. Only a plan awaiting review can change. Missing entity/symbol, stale version/digest, invalid rename, and persistence failure reject the edit. This edits the planned declaration, not workspace source.

## `session.plan.get`

Read a selected saved plan or the execution report linked from a timeline row.

For an `execution-report-<exchange_id>` target, omit `revision`. The host resolves the saved report through the session's visible exchange notice. The response has `state: "execution_report"`, the target ID, session ID, title, working path, document version, model revision and review digest. Both version fields refer to the accepted revision. The report has its own annotations and cannot receive plan decisions.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** plan_id and optional revision.
- **Result and effects:** Returns the requested plan representation.
- **Boundary:** Selecting an old revision does not make it the current editable plan.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Requires `plan_id` (string). Optional `revision` is a positive integer identifying a historical model revision. Returns [PlanRecord](runtime-schemas.md#planrecord). A historical result substitutes the captured title, working path, document version, model revision, and review digest, and adds `historical_revision`. Missing artifacts, plans owned by another session, plans without submitted reviews, and unavailable revisions fail. Reading does not select a task or resume execution and emits no progress.

## `session.plan.list`

List plans available for replanning/review.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** An empty parameter object.
- **Result and effects:** Returns the plan-choice inventory.
- **Boundary:** Listing does not accept a plan.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

No parameter fields. Returns an array of [PlanChoice](runtime-schemas.md#planchoice) for this session. Each choice identifies the plan, submitted digest if present, title, creation time, model revision count, current plan state, session name, and whether a completed execution exists. Empty results are valid. It does not select, approve, execute, or mutate a plan and emits no progress.

## `session.active.plan.test.delete`

Remove selected tests from the reviewed plan inventory.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** The captured test identities and plan edit context.
- **Result and effects:** Returns the updated plan projection/revision.
- **Boundary:** This edits the plan inventory, not arbitrary source files.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service/task_state.rs`](../../../rust/forge/crates/forge-harness/src/service/task_state.rs) and [`nvim/rust/forge/crates/forge-harness/src/broker/acceptance.rs`](../../../rust/forge/crates/forge-harness/src/broker/acceptance.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Requires `plan_id`, current review `digest`, `expected_version`, and a nonempty `tests` array of [PlanTestSelection](runtime-schemas.md#plantestselection). Each selected test must exist in the captured plan inventory. Removes those tests from a plan awaiting review. It updates version/digest and clears pending acceptance. The service routes the edit to the task command owner as `TaskCommand::EditPlan`, and `BrokerObserver::prepare_owner_plan_edit` appends it to the plan's `manual_changes`, which the review-delivery record and the retirement at the next model revision read; the broker refuses this method when it is dispatched to it directly. Returns `{ "plan": ..., "review_reload_required": true }`; when the request carries the open review document, the response carries the refreshed `review` instead of `review_reload_required`, or `review_error` when the edit committed but the review could not refresh. No dedicated session event follows. This changes planned test metadata, not source test files. Wrong owner/state, stale review, unknown tests, or persistence failure is explicit.

## `session.preview`

Read a compact preview of a saved session's timeline.

- **Context:** Shared host services. No calling session is needed.
- **Input:** `params.session_id` identifies the saved timeline.
- **Result and effects:** [SessionPreview](runtime-schemas.md#sessionpreview) contains display lines in timeline order.
- **Boundary:** The read does not acquire the target's lease, resume it, or invoke its provider.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Session ID forbidden. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

The indexed preview uses collapsed exchange summaries and eligible standalone rows. For a fork, the first row identifies the source session, followed by inherited exchanges and then the child's rows. Preview display limits are separate from the open document. A missing target fails the request. The editor aligns the final row with the bottom of the area the session picker leaves uncovered.

## `session.active.prompt.history.record`

Record a prompt-history entry.

- **Context:** Explicit existing session.
- **Input:** The prompt-history draft and its associated attachment information.
- **Result and effects:** Returns the updated history representation.
- **Boundary:** This records history and does not itself submit a provider turn.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Accepts [PromptDraft](runtime-schemas.md#promptdraft) with literal text and ordered attachment paths. Returns the saved prompt-history array. This writes reusable local draft history without invoking the provider.

## `session.prompt.history.recall`

Read the newest authored draft across sessions. Pass the returned opaque
cursor as `before` for the next older draft. The result carries `entry`, with
a JSON null value at the end. The request takes no session ID.

## `session.active.prompt.submit`

Submit a prompt through the retained direct-prompt service.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** The prompt input and supported submission/configuration fields.
- **Result and effects:** Returns the submission/session result and provider events.
- **Boundary:** Ordinary Lua submission uses input.apply. Recognized task text is normalized before provider admission and returns its command response, while ordinary text retains prompt submission behavior. Retain this endpoint only if the usage audit demonstrates a caller.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Requires nonempty `text` and accepts attachment selections in [PromptDraft](runtime-schemas.md#promptdraft). `operation_id` supplies stable identity for command normalization. User task commands such as `/goal` and `/plan` normalize to canonical session actions before provider admission; their response acknowledges the task transition, and the input coordinator delivers its pending entry separately. Ordinary text starts an exchange and returns [BrokerSnapshot](runtime-schemas.md#brokersnapshot) when that interaction settles. Paused or not-yet-entered tasks do not turn ordinary chat into task continuation.

The native coordinator also accepts `queued: true` for owned queued delivery and internal prompt-admission metadata. UI callers should use [session.active.input.apply](#sessionactiveinputapply) for queued text, preserving message/document identity rather than constructing that internal metadata. Provider events and document updates can precede the terminal response. Attachment, ownership, admission, provider, and finalization errors remain explicit. A response failure is not evidence that no durable input or partial provider output exists.

## `session.active.provider.capabilities.get`

Read the selected provider's capability manifest.

- **Context:** Explicit existing session/provider.
- **Input:** The explicit session context.
- **Result and effects:** Returns supported provider capabilities.
- **Boundary:** A capability listing is not permission to execute a tool.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

No parameter fields. Returns [CapabilityManifest](runtime-schemas.md#capabilitymanifest), containing backend identity/label, schema revision, optional provider version, notices, and capability entries. Each capability reports support independently of current provider availability. Discovery has a 30-second service deadline and may contact the provider. It does not run a user prompt or emit request progress. Unsupported operations must remain visible as unsupported rather than being inferred from a missing menu item.

## `session.active.provider.mcp.list`

Read MCP configuration/capabilities in the selected provider context.

- **Context:** Explicit existing session/provider.
- **Input:** The explicit session/provider context.
- **Result and effects:** Returns the MCP catalog/status.
- **Boundary:** Listing is distinct from changing settings or calling a server tool.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

No parameter fields. Returns an array of [McpDefinition](runtime-schemas.md#mcpdefinition), including each server's normalized state and available tool metadata. The session caches discovery under an MCP revision, which resource changes invalidate. Server configuration can appear before handshake completion. Disabled, loading, connected, authentication-required, failed, and unavailable states are distinct. It may contact the provider or its servers but does not invoke a tool, mutate configuration, or emit request progress. Apply the result only to the originating session/provider generation.

## `session.active.provider.mock_response`

Control a test provider's response barrier.

- **Context:** Explicit existing session/provider.
- **Input:** A mock-response command such as hold, wait, release, cancel, script, or expire_approval, with its matching identity.
- **Result and effects:** Returns the command-specific mock-control result.
- **Boundary:** Only the mock provider supports this test interface.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

A live integration-control endpoint available only for the mock provider. `operation: "hold"` accepts optional prompt `mode` and `any_session` (false by default), then returns a new hold `id`. `wait` requires that ID and waits until a matching provider prompt arrives, returning `id`, provider `session_id`, `mode`, and full `prompt`. `release` requires an arrived hold; `cancel` can discard an armed or arrived hold. Both return `id`, `released`, and `cancelled`. IDs belong to the selected session even when matching allows any provider session. Unknown, released, cancelled, or unarrived holds fail according to the operation. These barriers affect test provider responses, not production providers. `expire_approval` takes no other field: the session's permission coordinator fires every timed approval the root session awaits through the same path its elapsed deadline takes, recording a `Timeout` resolution and retaining continuation feedback, and returns the triggered count as `expired`. It fails when no timed approval is pending, and it leaves approvals without a deadline untouched.

## `session.active.provider.model.list`

List models available through the selected session's provider.

- **Context:** Explicit existing session/provider.
- **Input:** The explicit session context.
- **Result and effects:** Returns the provider model catalog.
- **Boundary:** Provider discovery can fail or exceed its discovery deadline.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

No parameter fields. Returns an array of [BackendModel](runtime-schemas.md#backendmodel), with provider-advertised reasoning/context controls and saved workspace preferences applied. Discovery may contact or launch the configured provider and has a 30-second service deadline. Resolving a default selection can emit session events before the response. No prompt or request-progress stream is produced. Catalog failure is explicit, not an empty-success fallback.

## `session.active.provider.skill.list`

Read skills available to the selected provider context.

- **Context:** Explicit existing session/provider.
- **Input:** The explicit session/provider context.
- **Result and effects:** Returns the skill catalog.
- **Boundary:** Listing does not toggle skills or run them.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

No parameter fields. Returns an array of [SkillDefinition](runtime-schemas.md#skilldefinition): name, description, enabled/user-invocable flags, optional resource binding/scope, path, source, and argument hint. Empty supported catalogs return `[]`. Unsupported skill discovery fails explicitly with `unsupported provider capability: skill_catalog`. The discovery deadline is 30 seconds. It may contact the selected provider but does not invoke a skill, change its enabled state, or emit request progress.

## `session.active.question.answer_batch`

Commit an ordered set of user answers or optional dismissals atomically. The owner
returns one question snapshot only after every entry has validated and committed.

Supply `operation_id` and a nonempty `answers` array. Each entry contains
`question_id`, `revision`, and `action`, where `action` is an ordinary `answer`
(selected option with optional feedback, or custom text) or `dismiss`. Duplicate
question IDs, stale revisions, invalid options, and dismissal of required questions
reject the whole batch. Retry the identical payload with the same operation ID to
recover its original result without another delivery. New content needs a new ID.
Message answers sharing task attribution enter one provider input; waiting tools
receive their resolved records through their existing destination.

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission:
`ordinary`. Recovery: caller retries with the batch operation ID.

## `session.active.question.answer`

Commit an answer or ask for clarification about a pending question.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** The question target, answer payload, and ordering/operation identity.
- **Result and effects:** Returns the updated question/session state.
- **Boundary:** Reject a target that no longer names the active question revision.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

For ordinary questions, supply `command` with `operation_id`, `question_id`,
`revision`, and `action`. An answer action is `{kind:"answer",answer:{kind:"selected",
option_id,feedback?}}` or `{kind:"answer",answer:{kind:"other",text}}`. Use
`{kind:"clarify",text}` to ask for more information while the decision stays pending. The transaction
returns the current question snapshot and publishes `questions_changed`. The same
operation may be retried with identical content. Stale revisions and invalid choices
fail without changing the question. A waiting tool receives its committed answer
directly. Other answers and clarifications stay in the question outbox until the
provider acknowledges them. Plan review continues to use its captured
`target` and explicit execution confirmation.

For target-form plan/workflow questions, supply `operation_id`,
`target:{owner,id,set_id,revision}`, `question_id`, and a typed `response`. The
current owner values are `plan`, `plan_review`, and `interaction`. The historical
`plan_acceptance` spelling remains a decoding alias; always use
the source and revision from the observed elicitation. Optional `answer_order` is
`[writer,sequence]` and prevents an older answer from replacing a newer answer
from that writer. The service sends a correlated owner event. It does not start a
task command or write from an RPC worker. The answer, dependent task snapshot,
immutable retry receipt, and retained `question_updated` notification commit in
one SQLite transaction. Identical retries return the original result without
reapplying the answer or duplicating its notification. Old receipts lacking a
notification acquire one transactionally on retry.

Failures use stable codes: `question_answer_invalid`,
`question_answer_identity_conflict`, `question_target_missing`,
`question_revision_changed`, `question_answer_rejected`,
`question_answer_receipt_invalid`, and `question_answer_state_unavailable`.
Owner intake/observation failures retain their `question_event_queue_full`,
`question_owner_closed`, or `question_event_observation_lost` categories. A lost
observation does not prove that the answer failed to commit; retry with the same
operation identity and payload to retrieve its receipt.

## `session.active.question.continue`

Continue after required answers have committed.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** A captured question target with owner, ID, set ID, and revision, or an active task.
- **Result and effects:** Returns continuation/session state.
- **Boundary:** The handler captures the question identity and routes through ContinueWorkflow. The owner rejects stale targets, revalidates revision-scoped answers, and either commits AwaitingInput or dispatches the approved work once. Retrying a command resolves its original receipt.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Supply a captured `target` and stable `operation_id` for a question set. The target must identify the active elicitation and all required answers must have committed. Without a question target, Continue requires an active task. A plan awaiting review uses the canonical acceptance command. The owner consumes the committed feedback and schedules the continuation through task state or, for a taskless interaction, the question system. Continuation is a separate action from saving an answer. Missing answers, stale targets, failed admission, and provider errors fail explicitly. A later turn failure leaves previously committed answers intact. [QuestionTarget](runtime-schemas.md#questiontarget)

## `session.active.question.skip`

Skip an explicitly targeted pending question.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** The question target and ordering/operation identity.
- **Result and effects:** Returns the updated question/session state.
- **Boundary:** Skipping is an explicit answer-state mutation.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

For ordinary questions, use `command` with `action:{kind:"dismiss"}`. Only
pending optional questions can be dismissed. Required questions can be answered,
clarified, or explicitly withdrawn by the model; closing their picker leaves the
gate active.

For a target-form question, this route sends the same owner event as answering,
with an explicit `skipped` response. The target must permit skipping. It shares
the answer route's atomic persistence, retry, publication, and error contracts;
closing a question dialog does not invoke this route.

## `session.active.rename`

Only automatic first-prompt naming supplies `opening_exchange_id`. The name must still be empty and the exchange must still be the first visible opening. An explicit rename drops that association, even if the text is unchanged.

Change a session's saved display name.

- **Context:** Lifecycle: explicit target/source where applicable.
- **Input:** The target session identity and new name.
- **Result and effects:** Returns the renamed session information.
- **Boundary:** Renaming does not change the session's stable ID.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Requires `session_id` (string) equal to the calling-session envelope and `name` (string). The service trims the name. Optional `expected_name` (string) fences an edit against a concurrent rename. Returns the updated [HarnessSession](runtime-schemas.md#harnesssession), including its new update timestamp. The metadata write validates the owning lease and fails on a mismatched target, lost owner, or changed expected name. It emits no provider prompt or progress. A retry without `expected_name` is a new unconditional metadata write.

## `session.resume`

Open an explicitly identified saved session.

- **Context:** Lifecycle: explicit target/source where applicable.
- **Input:** The target session_id and supported resume options.
- **Result and effects:** Returns the resumed session snapshot.
- **Boundary:** Unknown sessions and ownership/lease conflicts are explicit failures.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

Requires an explicit envelope context and the saved target's `session_id` in the parameters. Returns [BrokerSnapshot](runtime-schemas.md#brokersnapshot) from the existing controller or opens one with the saved provider. A lease conflict returns `session_lease_conflict` with the target in `data.session_id`, the same shape as session-opening initialization. The editor applies the snapshot only while the original destination still belongs to the request.

## `session.active.state.get`

Read the current session snapshot.

- **Context:** Explicit existing session.
- **Input:** An empty parameter object.
- **Result and effects:** Returns session state for reconciliation and presentation.
- **Boundary:** Do not apply a stale snapshot over newer local input.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

No parameter fields. Returns [BrokerSnapshot](runtime-schemas.md#brokersnapshot), including the session, current task/plan, capabilities, approval/question state, runtime epoch, and monotonic snapshot/timeline revisions. The skipped native `exchange` and `timeline` fields are not part of this result. Reads current in-memory admission state without starting a provider turn or taking another session's lease. While a running turn holds the session broker, the session owner answers from committed state and the last published runtime metadata instead of waiting for the turn to finish. No request progress is emitted. Reject snapshots from an older epoch or lower revision before updating the buffer.

## `session.active.task.get`

Read the session's optional active task.

- **Context:** Explicit existing session.
- **Input:** An empty parameter object.
- **Result and effects:** Returns one serialized ActiveTask or null, never a list of historical task records.
- **Boundary:** This reads HarnessSession.active_task without selecting or resuming anything. Exchanges do not supply task authority.
- **Inspected source:** [broker/observation.rs](../../../rust/forge/crates/forge-harness/src/broker/observation.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

No parameter fields. Returns the selected session's [ActiveTask](runtime-schemas.md#activetask), or JSON null when no task is selected. Completed and paused states remain distinguishable in the task value. This is a read, not task resumption. It emits no progress and does not invoke the provider.

## `session.trace.clear`

Clear the selected session's trace records.

- **Context:** Explicit existing session.
- **Input:** The explicit session context.
- **Result and effects:** Clears the selected session log and its three rotated segments, then returns its trace status.
- **Boundary:** Other session records retain their own ownership.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/service.rs`](../../../rust/forge/crates/forge-harness/src/service.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `none`.

### Contract

No parameter fields. Clears the selected session's trace file and returns [TraceStatus](runtime-schemas.md#tracestatus): effective enabled state, path, and whether tracing was configured. This changes diagnostic storage only, not the session transcript or other sessions' logs. Filesystem failure is explicit. Use the returned path rather than inferring it from the current directory.

## `session.active.turn.cancel`

Cancel the selected session's current execution.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** The explicit session context and accepted control fields.
- **Result and effects:** Returns cancellation/control state.
- **Boundary:** Cancellation must not be replayed as a new prompt.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `control`. Recovery: `session_command`.

### Contract

Accepts optional root `target`, `operation_id`, and
`restore_prompt_if_no_output`. Pass the observed activity's `foreground_id`
to bind Stop to that exact foreground. For a checks-only view, pass the
visible `check_run_id` with any known foreground ID. Between turns, pass a
null `foreground_id` plus the observed `runtime_epoch` and
`last_foreground_id`. When the editor still holds the last foreground ID
and sees its live terminal, set `terminals_visible` and include the same
epoch and last foreground ID to select the terminal after the turn settles.
These scopes keep a delayed Stop from selecting new
work. The response contains the command identity, sequence, revision,
cancellation outcome, and effective input suspension, control revision, and
operation identity. `input` holds the input queue snapshot as the Stop
committed it, and the editor applies it before it treats the Stop as settled,
because the matching `input_changed` event can arrive after the response.
Resource collection continues after acknowledgement.

The retired `session.turn.restart` method is unsupported. Configuration commands
own any required collection and replacement dispatch through the session FIFO.

## `session.active.turn.interrupt`

Send with an explicit session ID and no action fields. The host captures the
active root invocation and selects the pending user steers. If it finds none,
the command reports no work. Otherwise it interrupts the root invocation and
continues its exchange. The result reports the interrupt outcome. The
replacement's provider start confirms the steers it carries into that turn.

## `session.active.turn.steer`

Steer active execution through the coordinator.

- **Context:** Explicit existing session; coordinator handles control methods.
- **Input:** The steering text and accepted control fields.
- **Result and effects:** Returns steering admission/result state.
- **Boundary:** Reject child targets before interpreting task syntax. Recognized task text uses shared command normalization before provider steering and returns the command result. Ordinary steering retains its accepted/unaccepted cancellation semantics.
- **Inspected source:** [`nvim/rust/forge/crates/forge-harness/src/broker/mod.rs`](../../../rust/forge/crates/forge-harness/src/broker/mod.rs).

**Transport:** Required explicit session ID. Readiness: `runtime`. Admission: `ordinary`. Recovery: `session_command`.

### Contract

Requires nonempty `text`, optional root `target`, and optional attachment input in the same shape as [session.active.prompt.submit](#sessionactivepromptsubmit). The service resolves attachments and persists a steering submission before delivering through the active parent-input boundary or provider-native steering. Returns `{ "steered": true, "delivery": "direct" }` when delivery is accepted. This is not a new completed exchange. Wrong target, missing attachment, unavailable steering, or provider rejection fails. A submitted goal/plan command should use the canonical task action rather than being treated as literal steering text.

## `thread.open`

Reserve or reopen a read-only discussion. Supply the originating session ID
in the envelope when a chat started the discussion. Parameters contain
`fork_session_id` (UUID), `source_label`, and `reservation` with `scope`,
`anchor`, and `opening_input_id`. The reservation and child commit together.
The host uses `source_label` to name a newly created discussion.
If the origin has a usable committed checkpoint, the host waits for the native
fork and reports any fork failure. Without a checkpoint, the discussion starts
fresh on the origin's provider. Without an origin, it starts fresh on the
configured provider. A standalone opening can supply `provider` to choose a
selectable provider. A retry must agree with the saved provider if supplied.
On success the host returns `{ "fork_session_id": "…" }`.
Retry with the same envelope and reservation to reuse the session. Submit prompts to it
through the ordinary input queue.

## `thread.list`

Read legacy confirmed fork links in a source comparison. Current review views
read `review.thread.list` instead. Supply the scope as
the parameter object. Each link contains `fork_session_id`, `opening_input_id`,
the typed `source_anchor`, the discussion's `read_only` state, and its model
settings. Links with an origin also contain `origin_session_id` and `origin_name`. The read spans
standalone and chat-originated discussions and needs no session lease.
It omits archived discussions. Saved model settings include `context_window`,
`model_label` and `resolved_model` when available.
When Forge has the original selected line range, `source_anchor.line_range`
contains the two one-based endpoints for display.
Status links can also carry `source_anchor.snapshot`. Request Changes carries
the same optional `snapshot` on its source. Each records the private Git
`blob` ID, reviewed `side` (`old` or `new`) and optional original inclusive
one-based `line_range`. Remapping the display leaves these values intact.

A Status scope identifies a worktree and base commit. A Plan Review scope
identifies a plan and saved revision. A pull request scope identifies the
GitHub host, repository, PR number, and base and head commits. See the
[scope and anchor declarations](../../../rust/forge/crates/forge-harness-storage/src/thread.rs)
for their fields.

## `thread.exchange.list`

Read the inline exchange projection for the session in the envelope. An empty
parameter object returns the displayed prompt and summary-selected response
with their stream IDs and owning exchange ID. An active exchange can include
its execution state. Pass `include_handoff: true` to also read the original
opening excerpt and saved steers for an explicit change request. Ordinary
expansion uses only the summary projection and reads no turn or event rows.
An exchange whose recovered outcome is interrupted or cancelled carries
`interrupted: true`. The editor shows it when there is no saved answer.

For a Status change request, pass `change_input_id` and address the session
that received the input. This selects only the visible Status exchange
opened by that input. A queued or missing input returns an empty list.
For a document-owned thread entry, pass `input_id` and, once known,
`exchange_id`. Both must match the session in the envelope. Without a selector,
the read starts at the discussion fork's opening.

## `review.thread.list`

List unarchived threads for `{ scope }` without opening a Harness session.
The scope identifies a worktree and HEAD, a checkout and branch comparison,
a commit, a PR, or a plan revision. A thread carries its stable `thread_id`,
original `source_scope` and `anchor`, ordered `entries`, and archive state.
The original source scope pins the reviewed revision even when the thread
store follows a named branch or PR.

## `review.thread.update`

Write `{ scope, thread_id, action }` without a session in the envelope.
`append` records an entry with its `session_id`, opening `input_id`, and prompt,
creating the thread with the supplied `source_scope` and `anchor` if needed.
`link_exchange` records the `exchange_id` only if the addressed session and
input opened it. `archive` hides the addressed thread without stopping any
turn or changing session archive state. The host returns the updated thread.
Retry an uncertain update with the same identities.

## `thread.status.get`

Render the resident Harness status for the unfinished exchange in the session
named by the envelope. Supply the card's interior `width` profile. The result
contains `exchange_id` and the rendered `block` with text and decorations, or
null when no live status is available. The host reads its in-memory presentation
and uses the same renderer as the session status split. In a discussion
the working row includes successful and total tool counts and the current
thought when enabled. Its decorations use UTF-8 byte offsets after clipping
to the card width. When an answer is available, `response` carries its
current `text` and `stream_id`. Apply both status and answer only to a
matching `exchange_id` in the addressed card.

## `thread.archive`

Address the session that owns the card in the envelope. Send
`{ "kind": "discussion" }` for a confirmed agent-only discussion or
`{ "kind": "change_request", "input_id": "…" }` for a Status request
addressed to that conversation. The host validates the saved opening,
rejects walkthroughs and stops the captured foreground through ordinary Stop.
For change requests only the matching opening input qualifies for Stop.
The host returns `{ "archived": true }` after saving the session archive
preference. The history and thread links remain available after unarchiving.

## `status.change.list`

Read queued and admitted change requests for the supplied Status comparison.
The result omits requests when the recipient or linked discussion is archived.
Each request includes its originating `session_id`, `input_id`, displayed
`prompt`, and captured `source` anchor. An admitted request also has its
`exchange_id` and `stream_id` for timeline navigation. The read spans
originating sessions and needs no session lease.
