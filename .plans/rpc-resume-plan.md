# Forge session RPC ownership and read-only resume

## Problem

When another Neovim owns the last Harness session, `:ForgeHarness` tries to resume it and opens a **Session in Use** picker on a lease conflict. The lease prevents two hosts from controlling one provider conversation. It does not prevent a second host from reading committed history. The current startup flow treats both operations as resume.

The same distinction is missing from some RPC routes. For example, [`session.exchange.list`](../nvim/rust/forge/crates/forge-harness/src/broker/observation.rs#L1317) reads saved history, but [the host resolves a session controller first](../nvim/rust/forge/crates/forge-harness/src/service.rs#L3066). That lookup can try to acquire a lease before the read runs. The method also returns two different row types depending on the `picker` parameter.

## Goals and scope

On a lease conflict, `:ForgeHarness` opens the saved transcript in the requested tab without acquiring the source lease, starting a provider conversation, or subscribing to live events. The saved view has no composer and never refreshes itself. `c-r` repeats the original open flow for the same session ID. Forking from either view uses the same host request and the same turn picker.

An owner-only request never opens or recovers a controller implicitly. A lease-free read never needs one. The wire contract exposes the distinction to clients without adding a `historical` namespace. The API changes do not alter the persisted schema, session identity, lease semantics, provider adapters, or the native turn Stop path. Live mirroring, forced takeover, and cross-host forwarding of owner commands are out of scope.

## Proposal

### Caller contract

The [wire contract](../nvim/lua/forge/protocol_contract.json) declares an ownership policy for each session RPC. `session_id` still identifies the target in the envelope for per-session calls. Catalog and other shared calls keep their documented input shapes unless the mapping below explicitly changes them.

| `ownership` | Meaning | Examples |
| --- | --- | --- |
| `none` | No pre-existing ownership is required for the target. Other authorization and consistency checks still apply. A read never acquires ownership. | `session.transcript.get`, `session.exchange.list`, `session.fork.turn.list` |
| `required` | Dispatch looks up the already-open local owner. An absent or closing controller is an error, not a reason to resume. | `session.active.input.get`, `session.active.turn.cancel` |
| `acquire` | The operation can explicitly open an owner. | `session.resume`, `session.new`, the session-opening mode of `session.initialize` |

In the mapping below, every `session.active.*` method is `required`. Only `session.initialize`, `session.new`, and `session.resume` are `acquire`. All other session methods are `none`. Services-only initialization opens the shared runtime. Fork admission checks the source and acquires ownership for the distinct child. Session unload keeps its specialized ownership check so a retry after collection can return the recorded stopped epoch. Explicit resume retires that record under the existing reopen lock. [Session unload](../nvim/rust/forge/crates/forge-harness/src/service/stop_session.rs#L22)

Keep `session_context` and `ownership` independent. For example, Status question links use the envelope session ID, worktree, and base together even when the host can read them lease-free. Prompt recall takes its cursor alone. The saved viewer offers transcript navigation, retry, fork, and saved usage. A method's `none` policy alone does not expose catalog mutations in that viewer. The host enforces workspace, session membership, provider capability, and revision checks at the existing boundaries. [Status query](../nvim/rust/forge/crates/forge-harness/src/storage/status_question.rs#L56)

### Open and retry

The editor first uses the normal Harness open flow. Both session-opening initialization and explicit resume encode a typed lease failure as `session_lease_conflict` with `data.session_id`. Share the conversion between the initialization and ordinary request error paths. A request for a known ID accepts only a conflict naming that ID. Cold startup takes the selected ID from the conflict. Other failures go to the caller's normal error handler. [Initialization error](../nvim/rust/forge/crates/forge-harness/src/service.rs#L4148) · [Resume](../nvim/rust/forge/crates/forge-harness/src/service.rs#L3935) · [Request error](../nvim/rust/forge/src/host.rs#L829)

After a conflict, initialize shared services if needed and request `session.transcript.get` for the exact target. Stage the saved view until the read succeeds, then install it in the requesting tab and release any provisional live panes, mappings, and subscriptions. A failed read reports its cause and preserves an existing readable view. Keep the fallback in the Harness open and retry flow. Explicit New, provider switching, and callers that require a composer keep their existing success and error semantics.

The saved view renders committed history with the existing transcript renderer, omits the composer and owner-only controls, and renders one line in the normal status style:

> Read-only · Saved transcript (c-r try to take control)

The shared command spec supplies the `c-r` mapping, displayed key, and help text. Retry explicitly resumes the saved session ID. Concurrent opens may share service startup. Each explicit resume consumes a success or conflict only for its requested ID, including callers queued during initialization. A successful response replaces the saved view in its tab. A repeated conflict reads a fresh snapshot and restores the cursor to its previous block when that block survives. A failed retry leaves the last readable snapshot on screen. Closing the saved view releases its editor resources.

Each open attempt captures the host generation, destination tab and buffer, and a per-view request generation. Closing or repurposing the view invalidates its callbacks. Switching focus to another tab leaves a valid destination in place and preserves the user's focus. A successful resume belongs to the host even if its destination has gone away. Discard the stale UI activation and leave the controller discoverable as active through the ordinary session list, where the user can reopen or stop it. Sending Stop from a stale callback could unload a controller another tab has already adopted. [Session catalog](../nvim/rust/forge/crates/forge-harness/src/service/shared.rs#L668)

Use a separate saved presentation with the shared transcript renderer. Opening or focusing that presentation must never bind the session as the editor's active input destination. Bind the live composer, snapshot, and event stream only on successful live activation.

### Remove startup recovery picker code

The saved view replaces both the picker that `:ForgeHarness` opens on a lease conflict and the nested session-selection flow that picker starts. Delete the startup-only plumbing rather than keeping it as a fallback.

| Surface | Remove | Keep |
| --- | --- | --- |
| [Harness startup view](../nvim/lua/forge/views/harness/init.lua#L47) | `lease_conflict_options()` and the **Session in Use** popup in `finish_start()`. Delete the New, Select, Fork, and Retry branches, the nested picker invocation and its custom `on_select` and `on_cancel` callbacks, startup cross-provider and worktree filters, and the popup's confirmation and cancellation state. | The structured conflict check that opens the saved view, normal startup error handling, and the explicit `:ForgeHarnessNew` command. `c-r` uses the same open flow instead of a recovery callback. |
| [Shared session picker](../nvim/lua/forge/views/harness/session_picker.lua#L17) | The startup-only `leased_id`, `native_fork` override, and `disabled_reason` options, their instance fields, the injected active-row mutation and selection check for `leased_id`, and the startup-only preview-label and refusal plumbing. | Real session activity and row-level fork eligibility. Keep `include`, `on_select`, and `on_cancel` because [`/provider` uses them](../nvim/lua/forge/views/harness/controller.lua#L3464) to filter destinations, switch providers, and return to the parent menu. Keep regular `/sessions`, including its separate active-row action menu, preview, and management actions. Do not change the generic picker callback or disabled-row APIs. |
| [Lua client](../nvim/lua/forge/client.lua#L1385) | `session_resolve_lease_conflict()` and the `lease_conflict_action` initialization option, including the compatibility branch that turns it into a new-session request on an existing host. | Ordinary `session.resume`, `session.new`, services-only initialization, and `session.fork`. |
| [Rust initialization](../nvim/rust/forge/crates/forge-harness/src/broker/mod.rs#L2831) and [conflict response](../nvim/rust/forge/crates/forge-harness/src/service.rs#L4163) | Remove `InitializeRequest::lease_conflict_action` from the wire schema and remove its construction, clearing, and force-new branches. Remove the conflict payload's `native_fork` field, which only fed the startup menu and picker. | Keep explicit session creation driven by `new_session_name` or `session.new`. Verify blank names still request a new session. Keep the structured `session_lease_conflict` code, source ID, lease enforcement, and normal fork capability checks. |
| Fixtures and docs | Remove tests and recordings that only cover the startup popup or its recovery option. Delete the startup recovery behavior from command docs and the retired option and helper from the API docs. | Replace popup expectations with the saved-view flow. Keep coverage for conflict enforcement, explicit New, the regular session picker, and provider-switch selection and cancellation. |

### Saved transcript and host dispatch

Use two lease-free reads. Neither needs a resident document. Each request opens a short read transaction and completes before the editor waits for further input.

- `session.transcript.get` takes the target session in the envelope and the normal render options. Validate the session and workspace, resolve the effective display preferences, and return ordered collapsed blocks and their available detail targets from one committed snapshot. Include standalone notices, compactions, and the committed opening and saved progress of an unfinished exchange once. Reuse the unfinished-row projection with its **recorded state**. The picker can infer an interrupted outcome for a detached session, which would mislabel a turn still running in another Neovim. An empty accessible session returns an empty transcript. A fork shows its own locally recorded rows. [Indexed summaries](../nvim/rust/forge/crates/forge-harness/src/storage/event_store/projection.rs#L176) · [Unfinished row](../nvim/rust/forge/crates/forge-harness/src/storage/event_store/projection/display/open.rs#L5) · [Saved timeline](../nvim/contributing/forge/architecture/timeline.md#saved-timeline-hydration)
- `session.transcript.detail.get` takes the same session ID and a typed target returned with the row. A section target identifies the owning exchange or standalone entry, fold, and expected saved version. A body target identifies its block, source version, and next offset. Return replacement blocks for that target, with any nested targets or continuation. Reuse indexed expansion with the resident checks argument absent. Resolve membership, compare the target, and read its content inside the same transaction. Keep the stored stream ID and exclusive byte extent together when continuing text. [Saved section reader](../nvim/rust/forge/crates/forge-harness/src/storage/event_store/projection.rs#L279) · [Pinned text pages](../nvim/rust/forge/crates/forge-harness/src/storage/event_store/projection.rs#L101)

There is no persisted transcript-wide revision. Derive each expected version from the indexed facts that identify that particular target. For authored text use its stream and extent, and for a versioned artifact use its saved revision or object identity. For a grouped fold, capture its ordered member identities and the version or display facts that affect the requested section, using indexed metadata only. An unchanged heading or member count alone cannot establish equality. The host resolves the target again under the requesting session's visibility rules. A missing member, changed version, or rolled-back target produces a structured missing or changed result. Commits to an unrelated exchange leave the target usable. Expose expansion only for scopes with a verifiable saved address. Render other scopes as summaries, including details held only by the live tool or check owner.

Lua owns fold choices and loaded ranges for the saved buffer. Apply a reply only to the same view generation, fold request, and offset. Collapsing and reopening a fold invalidates the earlier request. On a missing or changed target, keep the displayed rows and offer the existing `c-r` retry. Only a successful new opening projection replaces the surrounding transcript. Read each section from its indexed owning rows and load body content on demand by the requested byte range.

Apply the ownership check before the first operation that could load or mutate a controller. Trace request normalization and task admission, command status and receipt replay, review preparation, and the outer document router including `open_diff`. Carry the admitted local owner through execution. Checking only the final broker dispatch leaves earlier implicit resume paths reachable. An absent or closing owner fails before recovery, mutation, or provider startup. Preserve the specialized unload retry, admission priority, publication order, and settlement behavior. [Router preparation](../nvim/rust/forge/src/router.rs#L588) · [Document routing](../nvim/rust/forge/src/router.rs#L686) · [Task admission](../nvim/rust/forge/crates/forge-harness/src/service.rs#L727)

### Remove retired RPC paths

- Delete the [`history_older` alias and `history_has_older` response fields](../nvim/rust/forge/crates/forge-harness/src/buffer/session.rs), including the helper that populates the fields. The indexed transcript already includes all collapsed exchange summaries. Keep live `sync` and on-demand fold reads. Update the stdio regression to exercise `sync` rather than the alias, and remove the retired fields from fixtures and API docs.
- Give `session.exchange.list` an empty, strictly decoded parameter object after both views use `session.fork.turn.list`. Reject a retired `picker` field so an obsolete caller cannot receive rollback rows as fork choices. [Current picker branch](../nvim/rust/forge/crates/forge-harness/src/broker/observation.rs#L1317)
- Remove implicit resume from ordinary RPC dispatch. Keep [`resolve()`](../nvim/rust/forge/crates/forge-harness/src/service.rs#L2321) or its equivalent for internal paths that intentionally reopen a session, such as detached fork recovery. Keep direct prompt submission under its new name because the check adapter integration script and host fixtures still use it.

### Forks, usage, and metadata

Both views reuse the fork commands and picker. Normal `/fork` sends the explicit source ID and optional name to `session.fork`. `/fork-at` reads settled choices from `session.fork.turn.list` and passes the chosen exchange and turn IDs to the same fork RPC. Resolve provider capabilities for the source and validate the exact boundary in the child-creation transaction. A pending latest turn uses the existing waiting-child flow. An exact turn that has disappeared or become ineligible reports the existing refusal. [Fork admission](../nvim/rust/forge/crates/forge-harness/src/service.rs#L3568)

Expose fork through the saved view's shared controls when the source provider supports it. An unused native fork can have an inherited provider head without a checkpoint. Copying that head requires an idle reservation held by the source's local controller. Let admission return its existing refusal when the viewer's host lacks that controller. Report it in the source tab. Open a child tab only after admission succeeds. This choice keeps the picker accurate for ordinary checkpoint-backed forks while leaving the final availability decision with the transaction. [Reservation check](../nvim/rust/forge/crates/forge-harness/src/storage/event_store/session/repository.rs#L502) · [Reservation acquisition](../nvim/rust/forge/crates/forge-harness/src/broker/fork.rs#L203)

Both views read token totals and saved breakdowns through the same usage calls. Render the stored report as soon as it arrives. A live view can request native billing and provider quotas independently. Apply billing only to the same session, breakdown selection, and live binding that requested it. Keep the existing native-ID deduplication, profile and model attribution, and exclusion of inherited fork usage. Missing or failed measurements remain unavailable. [Usage aggregation and native billing](../nvim/rust/forge/crates/forge-harness/src/service/usage_breakdown.rs#L245)

Keep rename owner-only as `session.active.rename`. Ordinary owner saves preserve the stored name, and generated renames compare the expected name in the transaction. Manual rename accepts an unconditional write. A second host also cannot publish its rename to the first owner's in-memory name cache. Route rename through the owning controller and retain both manual and generated behavior. [Name writer](../nvim/rust/forge/crates/forge-harness/src/storage/event_store/session/repository.rs#L219) · [Editor rename](../nvim/lua/forge/views/harness/session_name.lua#L30)

### RPC mapping and implementation effort

The mapping covers 89 current `session.*` request methods and 93 proposed methods. The document route becomes three methods for live operations, saved open, and saved detail. Exchange listing and usage breakdown each split in two. Counts use the contract's `methods` object. Difficulty **1** covers a mechanical change, **2** a small routing or caller change, **3** a handler extraction or split, **4** coordinated state or request paths, and **5** a new editor and host lifecycle. The shared ownership gate is **4/5** separately. “Rename only” includes the host, wire contract, callers, recordings, and tests.

| Current RPC | Proposed RPC | Change reason | Implementation change | Difficulty (1-5) |
| --- | --- | --- | --- | ---: |
| `session.initialize` | `session.initialize` | Bootstrap precedes ownership. | Keep services-only startup distinct from startup that opens a session. | 1 |
| `session.new` | `session.new` | Creates a new session and its controller. | None. | 1 |
| `session.resume` | `session.resume` | Explicitly tries to acquire the lease. | Share the typed conflict response with initialization and retry the exact ID. | 2 |
| `session.fork` | `session.fork` | Creates a child without owning the source. | Keep the host handler. Supply the explicit source ID from either view. | 2 |
| `session.delete` | `session.delete` | Deletes a saved target. | Keep deletion safeguards and caller and target identities. | 1 |
| `session.list` | `session.list` | Reads the session catalog. | None. | 1 |
| `session.preview` | `session.preview` | Already reads a compact saved preview. | None. | 1 |
| `session.pin.set` | `session.pin.set` | Writes catalog metadata. | None. | 1 |
| `session.archive.set` | `session.archive.set` | Writes catalog metadata. | None. | 1 |
| `session.performance.get` | `session.performance.get` | Reads saved model timings for a session. | Declare `none` and retain the existing shared reader. | 1 |
| `session.trace.clear` | `session.trace.clear` | Clears diagnostic logs. | None. | 1 |
| `session.document` | `session.transcript.get` | Opens saved history without a controller. | Return the collapsed projection and detail targets. Add the saved view and its in-place transition to live. | 5 |
| `session.document` | `session.transcript.detail.get` | Expands one captured section or body page. | Validate its saved address and version in the transaction that reads its blocks. | 3 |
| `session.exchange.list` with empty params | `session.exchange.list` | `/undo` needs saved exchange rows. | Extract the exchange read. Keep rollback preparation and application owner-only. | 3 |
| `session.exchange.list` with `picker = "fork"` | `session.fork.turn.list` | `/fork-at` needs settled turns and eligibility. | Extract the turn projection and provider availability checks. Remove `picker = "fork"` and use the same picker call in both views. | 3 |
| `session.exchange.answer.get` | `session.exchange.answer.get` | Answers and recorded progress come from committed data. | Look up the input within its session and resolve the same effective `status_thoughts` setting the owner uses. | 3 |
| `session.status.question.list` | `session.status.question.list` | Reads saved links for a session, worktree, and base. | Pass all three to the shared reader. | 2 |
| `session.prompt.history.recall` | `session.prompt.history.recall` | Recall searches saved drafts across sessions. | Drop the unused caller session ID and route the storage read directly. | 2 |
| `session.plan.get` | `session.plan.get` | Reads a specified saved plan or revision. | Extract the plan lookup and revision projection from controller dispatch. | 3 |
| `session.plan.list` | `session.plan.list` | Replanning choices come from saved plans and drafts. | Reuse the plan and draft readers without opening a controller. | 3 |
| `session.plan.declaration.get` | `session.plan.declaration.get` | Reads a submitted declaration revision. | Route the revision reader by session, plan, and revision IDs. | 2 |
| `session.usage.tokens.get` | `session.usage.tokens.get` | Recorded totals come from storage. | Move the query before owner lookup. | 2 |
| `session.usage.breakdown.get` | `session.usage.breakdown.get` | Both views need saved usage detail. | Extract stored aggregation. Render it without waiting for provider billing. | 3 |
| `session.document` | `session.active.document` | Live sync and controls use the owner's presentation. | Separate saved from live dispatch. Preserve live view IDs, revisions, and event ordering. | 4 |
| `session.stop` | `session.active.stop` | Unloads the local controller and releases its lease. | Preserve exact retries of a completed stop after controller removal. | 3 |
| `session.rename` | `session.active.rename` | The owner publishes the durable and cached name together. | Keep the transaction and generated-name comparison. | 1 |
| `session.state.get` | `session.active.state.get` | Reconciles live state and event position. | Rename only. | 1 |
| `session.health.get` | `session.active.health.get` | Checks whether the current controller responds. | Rename only. | 1 |
| `session.task.get` | `session.active.task.get` | Reads the current task. | Rename only. | 1 |
| `session.configure` | `session.active.configure` | Configures the running session. | Rename only. | 1 |
| `session.permission.set` | `session.active.permission.set` | Changes session tool permissions. | Rename only. | 1 |
| `session.input.timeout.configure` | `session.active.input.timeout.configure` | Changes live input timeout behavior. | Rename only. | 1 |
| `session.tui_test.toggle` | `session.active.tui_test.toggle` | Changes live tool configuration. | Rename only. | 1 |
| `session.command.apply` | `session.active.command.apply` | Admits a coordinated command. | Rename only. | 1 |
| `session.command.operation.get` | `session.active.command.operation.get` | Reconciles a coordinated operation. | Rename only. | 1 |
| `session.command.status.get` | `session.active.command.status.get` | Reads a submitted command's status. | Rename only. | 1 |
| `session.input.apply` | `session.active.input.apply` | Edits, submits, or controls live input. | Rename only. | 1 |
| `session.input.get` | `session.active.input.get` | Reads the live queue and its control revision. | Rename only. | 1 |
| `session.input.operation.get` | `session.active.input.operation.get` | Reconciles a queue operation. | Rename only. | 1 |
| `session.prompt.submit` | `session.active.prompt.submit` | Submits directly to the live controller. | Rename only. | 1 |
| `session.prompt.history.record` | `session.active.prompt.history.record` | Records a draft from the owned composer. | Rename only. | 1 |
| `session.turn.cancel` | `session.active.turn.cancel` | Stops the addressed foreground work. | Rename only. | 1 |
| `session.turn.interrupt` | `session.active.turn.interrupt` | Interrupts the active invocation so pending steers can continue. | Rename only. | 1 |
| `session.turn.steer` | `session.active.turn.steer` | Delivers steering into the active turn. | Rename only. | 1 |
| `session.approval.resolve` | `session.active.approval.resolve` | Resolves an outstanding approval. | Rename only. | 1 |
| `session.question.answer` | `session.active.question.answer` | Answers a pending question. | Rename only. | 1 |
| `session.question.answer_batch` | `session.active.question.answer_batch` | Answers pending questions in a batch. | Rename only. | 1 |
| `session.question.skip` | `session.active.question.skip` | Skips a pending question. | Rename only. | 1 |
| `session.question.continue` | `session.active.question.continue` | Continues a workflow waiting on question handling. | Rename only. | 1 |
| `session.status.question.save` | `session.active.status.question.save` | Links accepted live input to Status. | Rename only. | 1 |
| `session.agent.start` | `session.active.agent.start` | Starts a child under the live parent. | Rename only. | 1 |
| `session.agent.message.send` | `session.active.agent.message.send` | Routes input to a child. | Rename only. | 1 |
| `session.agent.followup` | `session.active.agent.followup` | Starts follow-up work for a child. | Rename only. | 1 |
| `session.agent.interrupt` | `session.active.agent.interrupt` | Interrupts a selected child. | Rename only. | 1 |
| `session.agent.interrupt_all` | `session.active.agent.interrupt_all` | Interrupts the parent's children. | Rename only. | 1 |
| `session.agent.model.list` | `session.active.agent.model.list` | Uses the parent's provider context. | Rename only. | 1 |
| `session.check.list` | `session.active.check.list` | Combines definitions with session overrides and task selection. | Rename only. | 1 |
| `session.check.status` | `session.active.check.status` | Reads or waits for a supervised run. | Rename only. | 1 |
| `session.check.complete` | `session.active.check.complete` | Advances session work after a check. | Rename only. | 1 |
| `session.check.override` | `session.active.check.override` | Changes session check overrides. | Rename only. | 1 |
| `session.check.editing.set` | `session.active.check.editing.set` | Changes session check-editing settings. | Rename only. | 1 |
| `session.check.delete` | `session.active.check.delete` | Uses the session's editing authorization. | Rename only. | 1 |
| `session.check.ignore.set` | `session.active.check.ignore.set` | Uses the session's editing authorization. | Rename only. | 1 |
| `session.exchange.rollback.prepare` | `session.active.exchange.rollback.prepare` | Captures authority against the current rollback boundary. | Reuse the extracted exchange-list reader for the `latest_exchange_id` fallback. | 2 |
| `session.exchange.rollback.preview` | `session.active.exchange.rollback.preview` | Reads an owner-prepared rollback preview. | Rename only. | 1 |
| `session.exchange.rollback.apply` | `session.active.exchange.rollback.apply` | Rewinds the conversation or restores files. | Rename only. | 1 |
| `session.exchange.recovery` | `session.active.exchange.recovery` | Handles interrupted restores through the owner. | Rename only. | 1 |
| `session.goal.set` | `session.active.goal.set` | Starts a goal and admits work. | Rename only. | 1 |
| `session.goal.pause` | `session.active.goal.pause` | Pauses current goal work. | Rename only. | 1 |
| `session.goal.resume` | `session.active.goal.resume` | Resumes goal work within an open session. | Rename only. | 1 |
| `session.goal.clear` | `session.active.goal.clear` | Clears the goal and settles related work. | Rename only. | 1 |
| `session.plan.freshness` | `session.active.plan.freshness` | Checks a working review against current sources. | Rename only. | 1 |
| `session.plan.accept` | `session.active.plan.accept` | Commits a review and starts execution. | Rename only. | 1 |
| `session.plan.cancel` | `session.active.plan.cancel` | Cancels the current planning or review workflow. | Rename only. | 1 |
| `session.plan.changes.request` | `session.active.plan.changes.request` | Returns a review to planning and queues work. | Rename only. | 1 |
| `session.plan.question.answer` | `session.active.plan.question.answer` | Answers through the working review. | Rename only. | 1 |
| `session.plan.entity.rename` | `session.active.plan.entity.rename` | Edits the working plan. | Rename only. | 1 |
| `session.plan.test.delete` | `session.active.plan.test.delete` | Edits the working plan's tests. | Rename only. | 1 |
| `session.plan.check.update` | `session.active.plan.check.update` | Edits a working plan's check selection. | Rename only. | 1 |
| `session.compact` | `session.active.compact` | Compacts the live provider conversation. | Rename only. | 1 |
| `session.provider.context.get` | `session.active.provider.context.get` | Inspects live provider context. | Rename only. | 1 |
| `session.provider.usage.get` | `session.active.provider.usage.get` | Reads quotas, resets, and the native session meter. | Load it only when the usage picker has a live binding. | 2 |
| `session.usage.breakdown.get` | `session.active.usage.billing.get` | Native billing requires a live binding. | Extract the provider lookup and preserve attribution when combining it with saved data. | 4 |
| `session.provider.capabilities.get` | `session.active.provider.capabilities.get` | Uses the current provider context. | Rename only. | 1 |
| `session.provider.model.list` | `session.active.provider.model.list` | Uses provider query context and workspace preferences. | Rename only. | 1 |
| `session.provider.skill.list` | `session.active.provider.skill.list` | Reads choices in the current provider context. | Rename only. | 1 |
| `session.provider.mcp.list` | `session.active.provider.mcp.list` | Reads session-specific MCP choices and status. | Rename only. | 1 |
| `session.provider.instructions.list` | `session.active.provider.instructions.list` | Lists instruction choices for the current session. | Rename only. | 1 |
| `session.provider.instructions.set` | `session.active.provider.instructions.set` | Updates instruction selection for the session. | Rename only. | 1 |
| `session.provider.mock_response` | `session.active.provider.mock_response` | Controls the mock provider attached to the session. | Rename only. | 1 |
| `session.lsp.authorize` | `session.active.lsp.authorize` | Authorizes a pending bridge request. | Rename only. | 1 |
| `session.lsp.analyze` | `session.active.lsp.analyze` | Analyzes source captured for a bridge request. | Rename only. | 1 |
| `session.lsp.respond` | `session.active.lsp.respond` | Delivers a result to a pending bridge request. | Rename only. | 1 |

## Alternatives

The design keeps exclusive control while letting users inspect the same history. These alternatives differ in how they handle that boundary.

| Alternative | Preserves one controller | Shows committed history | Added cost |
| --- | :---: | :---: | --- |
| Keep the conflict picker | Yes | Only through the separate compact preview | Users must leave the open flow to read the session. |
| Let the second host resume the session | No | Yes | The second host can mistake live work for interrupted work and run recovery against it. |
| Stream to a second editor | Yes, with separate read authority | Yes | Requires cross-host delivery, reconnect handling, and a live publication contract. The saved viewer does not need these. |
| Snapshot-only viewer | Yes | Yes | The viewer stays at its saved revision until the user retries open. |

## Risks and verification

The main risk is accidentally using the old implicit controller lookup in a saved read or owner-only request. Another risk is replacing a readable transcript with a late response from a tab the user has closed or repurposed. Keep request identity and document lifetime explicit, and test ownership and view replacement at their boundaries.

| Boundary | Required evidence |
| --- | --- |
| Wire and ownership | Compare the method mapping with the wire contract in both runtimes. Exercise an inactive ID and a remotely owned ID through document dispatch, command pre-admission, and an ordinary active request. Verify zero controller loads or recovery on those paths. An unload retry after collection returns the stopped epoch. Preserve session scoping for plan, answer, and Status reads, and cross-session scope for prompt recall. |
| Initial fallback and `c-r` | Use a host-integrated `MockProvider` regression to observe the conflict code **and target ID** on startup and explicit resume. Keep the source turn active through the reads, release it explicitly, then resume successfully. With Lua client mocks verify saved status and controls, zero live subscriptions, a fresh snapshot on repeated conflict, and live activation in the original tab. An ordinary error, missing session, or mismatched target ID cannot trigger fallback. |
| Late replies | Exercise a retry after the destination tab closes, a repurposed buffer, and two explicit opens for different IDs sharing startup. A late success leaves its local controller listed and reusable. The callback performs no tab creation, focus change, input rebinding, or implicit Stop. A tab switch alone preserves the original destination. |
| Picker cleanup | Verify startup passes no recovery-only options to the shared picker and never opens the nested picker. Preserve the separate `/sessions` active-row menu, `/provider` selection and cancellation, and both named and unnamed explicit New. |
| Saved rendering | Extend the hydration regression to verify that opening reads indexed summaries and their display prefixes, expanding reads the selected section, and paging reads the requested body range. Verify that unrelated bodies remain unloaded. Cover a running exchange rendered from committed facts, a new fork with empty local history, and a nested fold. Change a target while preserving its heading and member count, remove a target, and commit an unrelated exchange. Check that only the first two invalidate the relevant target. Cover collapse during load, a delayed page after retry, and zero polling. |
| Fork and rollback | Exercise both views against the same source and exact turn. Cover a checkpoint-backed remote fork, a pending latest turn, and an inherited head requiring a local reservation. A refusal leaves the source tab and lease intact and creates no child tab. A stale exact turn never forks at the latest turn. Undo's list stays readable, while preparation and application require ownership. |
| Usage | Saved totals and breakdown work without a provider binding. Live billing retains existing attribution and missing-data behavior. Provider failure does not hide committed usage. |
| Rename | Exercise manual rename, generated-name mismatch, and owner-cache publication. An inactive or remotely owned target rejects rename before any write. |
| Regression coverage | Preserve provider-native Stop, queue reconciliation, approvals, and plan review through the shared gate. Re-record changed Rust-to-Lua payloads and run the Lua tests that replay them. Use deterministic mocks or paused clocks rather than real contention and waits. |

## Migration and rollback

1. Establish ownership metadata, the shared owner lookup, and the common lease-conflict response. Trace calls to controller loading from router preparation through dispatch, including document operations, command normalization, and receipt handling. Move owner-only routes, callers, fixtures, and integration scripts together. Rename the owner-only name writer in this step.
2. Extract the two lease-free transcript reads and land the saved view, retry, and late-response handling. Remove the startup picker, its callbacks, recovery-only picker options, and obsolete Lua and Rust recovery paths in the same cutover.
3. Connect the shared fork picker, split stored usage from native billing, and move the remaining saved reads. Keep the existing shared performance reader and its `/health` caller.
4. Update [session RPC documentation](../nvim/contributing/forge/api/session.md), [Harness architecture](../nvim/contributing/forge/architecture/harness.md), [timeline architecture](../nvim/contributing/forge/architecture/timeline.md), [host and protocol architecture](../nvim/contributing/forge/architecture/host-and-protocol.md), and [user-facing commands](../nvim/docs/forge/commands.md) in the corresponding changes. Use the configured `rust-test` and `lua-test` checks during implementation. After the last source edit, run `rust-build` once and reuse the executable for `lua-host-test` and manual verification.

Bump the wire version and cut over the Lua client and Rust host together. After installing the update, restart Neovim so it launches the matching Forge host. Reject a mismatched pair at the handshake and remove retired aliases, parameters, response fields, and their decoders.

Roll back by restoring the matched client and host together. The existing store supplies all required identities and display data. Any incompatible persisted change requires separate approval.
