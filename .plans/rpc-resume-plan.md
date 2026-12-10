# Forge session RPC ownership and read-only resume

## Problem

When another Neovim owns the last Harness session, `:ForgeHarness` tries to resume it and opens a **Session in Use** picker on a lease conflict. The lease prevents two hosts from controlling one provider conversation. It does not prevent a second host from reading committed history. The current startup flow treats both operations as resume.

The same distinction is missing from some RPC routes. For example, [`session.exchange.list`](../nvim/rust/forge/crates/forge-harness/src/broker/observation.rs#L1304) reads saved history, but [the host resolves a session controller first](../nvim/rust/forge/crates/forge-harness/src/service.rs#L3066). That lookup can try to acquire a lease before the read runs. The method also returns two different row types depending on the `picker` parameter.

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

`session.active.*` corresponds to `required`. A contract check catches drift between a method's name, its policy, and its dispatch path. `session.initialize` has an acquisition-capable route, but services-only startup does not open a session. `session.fork` has no ownership prerequisite for the **source**. It creates an owner for the distinct child. `session.active.stop` requires the local owner on first execution and retains the existing ability to return a receipt for an exact retry after unloading it.

Clients use the contract to decide which actions a view can offer. The host remains authoritative and checks the controller when the request arrives. Session ownership does not replace repository permissions, provider checks, or revision validation.

### Open and retry

The editor first uses the normal startup or resume path. A successful response opens the live Harness view unchanged. On the structured `session_lease_conflict` error, the editor takes the target ID from the conflict, ensures shared host services are available, and requests `session.transcript.get` for that ID. No other error opens the saved view. An unreadable or deleted session reports the actual read failure.

The saved view renders committed history with the existing transcript renderer, omits the composer and owner-only controls, and renders one line in the normal status style:

> Read-only · Saved transcript (c-r try to take control)

The shared command spec supplies the `c-r` mapping, displayed key, and help text. The key repeats the same operation against the saved view's session ID, not whichever session became most recent. If resume succeeds, the normal live-open response replaces the saved view in the same tab. If ownership conflicts again, the normal fallback reads a new saved snapshot. That replaces changed summaries and includes new exchanges without a separate refresh path. Failed or stale responses do not replace another view or discard the last readable snapshot. Closing the view releases its editor resources without stopping the source.

Reuse live and saved transcript rendering rather than adding a second renderer or representing a saved view as an active session with limited permissions.

### Remove startup recovery picker code

The saved view replaces both the picker that `:ForgeHarness` opens on a lease conflict and the nested session-selection flow that picker starts. Delete the startup-only plumbing rather than keeping it as a fallback.

| Surface | Remove | Keep |
| --- | --- | --- |
| [Harness startup view](../nvim/lua/forge/views/harness/init.lua#L47) | `lease_conflict_options()` and the **Session in Use** popup in `finish_start()`. Delete the New, Select, Fork, and Retry branches, the nested picker invocation and its custom `on_select` and `on_cancel` callbacks, startup cross-provider and worktree filters, and the popup's confirmation and cancellation state. | The structured conflict check that opens the saved view, normal startup error handling, and the explicit `:ForgeHarnessNew` command. `c-r` uses the same open flow instead of a recovery callback. |
| [Shared session picker](../nvim/lua/forge/views/harness/session_picker.lua#L17) | The startup-only `leased_id`, `native_fork` override, and `disabled_reason` options, their instance fields, the injected active-row mutation and selection check for `leased_id`, and the startup-only preview-label and refusal plumbing. | Real session activity and row-level fork eligibility. Keep `include`, `on_select`, and `on_cancel` because [`/provider` uses them](../nvim/lua/forge/views/harness/controller.lua#L3553) to filter destinations, switch providers, and return to the parent menu. Keep regular `/sessions`, including its separate active-row action menu, preview, and management actions. Do not change the generic picker callback or disabled-row APIs. |
| [Lua client](../nvim/lua/forge/client.lua#L1385) | `session_resolve_lease_conflict()` and the `lease_conflict_action` initialization option, including the compatibility branch that turns it into a new-session request on an existing host. | Ordinary `session.resume`, `session.new`, services-only initialization, and `session.fork`. |
| [Rust initialization](../nvim/rust/forge/crates/forge-harness/src/broker/mod.rs#L2840) and [conflict response](../nvim/rust/forge/crates/forge-harness/src/service.rs#L4162) | Remove `InitializeRequest::lease_conflict_action` from the wire schema and remove its construction, clearing, and force-new branches. Remove the conflict payload's `native_fork` field, which only fed the startup menu and picker. | Keep explicit session creation driven by `new_session_name` or `session.new`. Verify blank names still request a new session. Keep the structured `session_lease_conflict` code, source ID, lease enforcement, and normal fork capability checks. |
| Fixtures and docs | Remove tests and recordings that only cover the startup popup or its recovery option. Delete the startup recovery behavior from command docs and the retired option and helper from the API docs. | Replace popup expectations with the saved-view flow. Keep coverage for conflict enforcement, explicit New, the regular session picker, and provider-switch selection and cancellation. |

### Saved transcript and host dispatch

Use the [indexed saved timeline reader](../nvim/contributing/forge/architecture/timeline.md#saved-timeline-hydration), not the compact picker preview. Read the opening projection from one committed SQLite snapshot. Reuse the addressed readers for fold or page requests the saved viewer exposes. Those reads happen only on request and do not refresh the surrounding transcript. Carry the captured row identity through the request and report a missing or changed target instead of expanding a different row. Leave uncommitted provider output in the owner's live view.

In [the outer router](../nvim/rust/forge/src/router.rs#L686) and [Harness dispatch](../nvim/rust/forge/crates/forge-harness/src/service.rs#L3036), separate shared reads and lifecycle operations from owner-only dispatch before resolving a controller. Use one owner lookup for `required` methods and keep acquire and recovery paths explicit. Keep the existing admission priority, publication order, and settlement behavior for live operations. The new read route adds no storage reads to streaming, turn settlement, Stop, or exchange close.

### Remove retired RPC paths

- Delete the [`history_older` alias and `history_has_older` response fields](../nvim/rust/forge/crates/forge-harness/src/buffer/session.rs), including the helper that populates the fields. The indexed transcript already includes all collapsed exchange summaries. Keep live `sync` and on-demand fold reads. Update the stdio regression to exercise `sync` rather than the alias, and remove the retired fields from fixtures and API docs.
- Delete the [`picker = "fork"` branch and its parameter validation](../nvim/rust/forge/crates/forge-harness/src/broker/observation.rs#L1304) from `session.exchange.list` once both views use `session.fork.turn.list`. Keep no alias or request translation.
- Remove implicit resume from ordinary RPC dispatch. Keep [`resolve()`](../nvim/rust/forge/crates/forge-harness/src/service.rs#L2321) or its equivalent for internal paths that intentionally reopen a session, such as detached fork recovery. Keep direct prompt submission under its new name because the check adapter integration script and host fixtures still use it.

### Forks, usage, and metadata

Both views reuse the same fork commands and picker. Normal `/fork` sends the source ID and optional name to `session.fork`. `/fork-at` loads settled rows from `session.fork.turn.list` and then submits the selected `exchange_id` and `turn_id` to the same fork RPC. The host validates the exact selection again when it creates the child. A stale or unavailable boundary reports an error rather than falling back to the latest turn. Reuse [existing fork admission](../nvim/rust/forge/crates/forge-harness/src/service.rs#L3567), including its handling of a pending source boundary. The child opens in a normal Harness tab. The source viewer stays read-only. Expose fork actions through shared controls rather than adding a composer to the saved view.

Both views read token totals and saved breakdowns through the same usage calls. [The current breakdown handler](../nvim/rust/forge/crates/forge-harness/src/service/usage_breakdown.rs#L245) combines stored measurements with live Copilot billing. Extract the stored projection first. A live view can also ask for native billing and provider quotas. The absence of either does not block the saved report and does not appear as zero spend. Preserve profile and model attribution, missing measurements, and the exclusion of inherited usage from a fork's total.

Rename is a metadata operation, but [the current writer](../nvim/rust/forge/crates/forge-harness/src/storage/event_store/session/repository.rs#L219) checks ownership. Make the shared write transactional and preserve the generated-name comparison. Before permitting a rename from a different host, verify that neither a live owner's later write nor an older host still using the same store can overwrite the result from a cached session record. If that guarantee cannot be met without a broader persistence change, split rename out of the cutover rather than weakening the lease or adding viewer polling.

### RPC mapping and implementation effort

The mapping covers all 88 current `session.*` methods. Splitting the document, exchange-list, and usage-breakdown contracts yields 91 proposed methods. Difficulty measures endpoint work: **1** is unchanged or a mechanical rename, **2** is a small routing or caller change, **3** extracts or splits a handler, **4** coordinates multiple state or request paths, and **5** adds a new editor and host lifecycle. The shared ownership gate is **4/5** separately. “Rename only” includes updating the host, wire contract, callers, and affected recordings and tests.

| Current RPC | Proposed RPC | Change reason | Implementation change | Difficulty (1-5) |
| --- | --- | --- | --- | ---: |
| `session.initialize` | `session.initialize` | Bootstrap precedes ownership. | Keep services-only startup distinct from startup that opens a session. | 1 |
| `session.new` | `session.new` | Creates a new session and its controller. | None. | 1 |
| `session.resume` | `session.resume` | Explicitly tries to acquire the lease. | Use one open flow for startup and `c-r`. Fall back only on a structured lease conflict. | 2 |
| `session.fork` | `session.fork` | Creates a child without owning the source. | Keep the host handler. Supply the explicit source ID from either view. | 2 |
| `session.delete` | `session.delete` | Deletes a saved target. | Keep deletion safeguards and caller and target identities. | 1 |
| `session.list` | `session.list` | Reads the session catalog. | None. | 1 |
| `session.preview` | `session.preview` | Already reads a compact saved preview. | None. | 1 |
| `session.pin.set` | `session.pin.set` | Writes catalog metadata. | None. | 1 |
| `session.archive.set` | `session.archive.set` | Writes catalog metadata. | None. | 1 |
| `session.rename` | `session.rename` | Names are catalog metadata. | Detach the transaction from controller dispatch. Keep expected-name checks and prevent stale owner writes. | 4 |
| `session.trace.clear` | `session.trace.clear` | Clears diagnostic logs. | None. | 1 |
| `session.document` | `session.transcript.get` | Opens saved history without a controller. | Reuse indexed saved projection and addressed reads. Add the snapshot-only view and its in-place transition to the live view. | 5 |
| `session.exchange.list` with empty params | `session.exchange.list` | `/undo` needs saved exchange rows. | Extract the exchange read. Keep rollback preparation and application owner-only. | 3 |
| `session.exchange.list` with `picker = "fork"` | `session.fork.turn.list` | `/fork-at` needs settled turns and eligibility. | Extract the turn projection and provider availability checks. Remove `picker = "fork"` and use the same picker call in both views. | 3 |
| `session.exchange.answer.get` | `session.exchange.answer.get` | Answers and recorded progress come from committed data. | Move the read to shared dispatch and preserve reasoning-summary visibility. | 3 |
| `session.status.question.list` | `session.status.question.list` | Reads saved links for a worktree and base. | Route the existing storage query by session ID. | 2 |
| `session.prompt.history.recall` | `session.prompt.history.recall` | Recall searches saved drafts across sessions. | Drop the unused caller session ID and route the storage read directly. | 2 |
| `session.plan.get` | `session.plan.get` | Reads a specified saved plan or revision. | Extract the plan lookup and revision projection from controller dispatch. | 3 |
| `session.plan.list` | `session.plan.list` | Replanning choices come from saved plans and drafts. | Reuse the plan and draft readers without opening a controller. | 3 |
| `session.plan.declaration.get` | `session.plan.declaration.get` | Reads a submitted declaration revision. | Route the revision reader by session, plan, and revision IDs. | 2 |
| `session.usage.tokens.get` | `session.usage.tokens.get` | Recorded totals come from storage. | Move the query before owner lookup. | 2 |
| `session.usage.breakdown.get` | `session.usage.breakdown.get` | Both views need saved usage detail. | Extract stored aggregation. Render it without waiting for provider billing. | 3 |
| `session.document` | `session.active.document` | Live sync and controls use the owner's presentation. | Separate saved from live dispatch. Preserve live view IDs, revisions, and event ordering. | 4 |
| `session.stop` | `session.active.stop` | Unloads the local controller and releases its lease. | Preserve exact retries of a completed stop after controller removal. | 3 |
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
| Wire and ownership | Match the method naming rule and ownership metadata in both runtimes. An active call to an inactive or remotely owned ID fails without claiming or recovering it. Explicit resume still succeeds after release. Exact `session.active.stop` retry still returns the prior receipt. |
| Initial fallback and `c-r` | Use `MockProvider` for the host-integrated regression and mock client responses for Lua view behavior. Cover initial conflict, no composer, no live subscription or startup picker, retry into a fresh saved snapshot with changed summaries, successful resume into the same tab, late responses, and startup errors other than a conflict. Assert that the source owner keeps its turn. |
| Picker cleanup | Verify startup passes no recovery-only options to the shared picker and never opens the nested picker. Preserve the separate `/sessions` active-row menu, `/provider` selection and cancellation, and both named and unnamed explicit New. |
| Saved rendering | Verify the view reads committed rows in order, renders saved summaries, and fetches addressed fold content without loading unrelated bodies. Confirm that the saved view does not poll. Cover missing or changed targets and view cleanup. |
| Fork and rollback | Verify both pickers submit the same source and selected boundary. Rejection of stale or unsupported fork turns opens no replacement source tab and does not fall back to the latest turn. The source keeps its lease. Undo's list stays readable, while preparation and application still require ownership. |
| Usage | Saved totals and breakdown work without a provider binding. Live billing retains existing attribution and missing-data behavior. Provider failure does not hide committed usage. |
| Rename and old-host coexistence | Exercise expected-name mismatch and an owner write after a lease-free rename. Confirm an older host sharing the same state format cannot revert the newer name. If that cannot be established, defer the lease-free rename. |
| Regression coverage | Preserve provider-native Stop, queue reconciliation, approvals, and plan review through the shared gate. Re-record changed Rust-to-Lua payloads and run the Lua tests that replay them. Use deterministic mocks or paused clocks rather than real contention and waits. |

## Migration and rollback

1. Establish the wire ownership policy and shared owner gate. Audit outer-router, Harness, Lua, fixture, and integration-script callers. Move owner-only routes and their callers together, including secondary entry points such as document operations.
2. Extract the lease-free saved readers and land the transcript fallback. Reuse the same resume flow for initial open and `c-r`. Remove the startup picker, its callbacks and shared-picker options, and the obsolete Lua and Rust recovery paths in the same cutover.
3. Connect the shared fork picker, split usage, and move the remaining saved reads. Keep lease-free rename last because it needs additional mixed-host verification.
4. Update [session RPC documentation](../nvim/contributing/forge/api/session.md), [Harness architecture](../nvim/contributing/forge/architecture/harness.md), [timeline architecture](../nvim/contributing/forge/architecture/timeline.md), [host and protocol architecture](../nvim/contributing/forge/architecture/host-and-protocol.md), and [user-facing commands](../nvim/docs/forge/commands.md) in the corresponding changes. Use the configured `rust-test` and `lua-test` checks during implementation. After the last source edit, run `rust-build` once and reuse the executable for `lua-host-test` and manual verification.

Bump the wire version and cut over the Lua client and Rust host together. After installing the update, restart Neovim so it launches the matching Forge host. Restarting Neovim is enough. No computer reboot or mixed-version rollout is required. Do not support older wire versions, RPC aliases, retired request or response fields, or fallback decoding. Reject a mismatched client and host at the handshake.

The wire cutover does not change the persisted state format or version. Roll back by restoring the matched client and host together without clearing history. If implementation needs an incompatible persisted change, stop and obtain explicit approval before proceeding.

## Open questions

Verify whether all saved fold operations the viewer needs can reuse the existing addressed readers while keeping view state local. If an operation depends on provider state or live document identity, leave that operation live-only rather than opening a controller from the saved path. Verify mixed-host rename behavior before including the lease-free rename in the wire cutover.
