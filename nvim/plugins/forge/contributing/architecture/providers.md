# Providers

[Harness](harness.md) owns session policy, user input and recovery. Provider adapters translate native conversations into a common stream of messages, tools, usage and outcomes. This lets the editor present one [timeline](timeline.md) while retaining differences in what each backend supports.

## Provider contract and ownership

The [registry](../../rust/crates/forge-providers/src/registry.rs) supplies identities, launch defaults and declared capabilities without starting a provider. Harness negotiates a binding for each conversation through the provider bindings crate. The binding retains its lease on the selected native instance. [Provider bindings](../../rust/crates/forge-provider-bindings/src/lib.rs) A live binding records the capabilities negotiated for that conversation, which can differ from the catalog.

The adapter owns native requests and interprets their replies. The shared turn runner collects the worker and its resources before publishing a terminal result. The scripted mock uses the same contract in process.

The instance registry allocates native instances for interactive sessions, Background, utility work and workspace discovery. It matches provider identity, launch arguments, state root and workspace. Each conversation owns a separate event reader and uses a session handle tied to its binding and instance generation. The registry tracks which native binding identifiers still have authority. At dispatch the handle checks that the binding and its instance still admit work, so session operations have the same scope with dedicated or shared allocation. Codex and Copilot each share instances across sessions with matching launch keys. Claude and Antigravity allocate dedicated instances. A shared instance can stay available for another binding after a conversation closes, and the host collects it at shutdown.

Codex opens a separate WebSocket for each binding on the shared app-server. The binding has its own reader for the native thread and its callbacks. Closing a managed binding unsubscribes its thread and checks writer release before dropping the socket. A caller-supplied server remains under its caller's control.

Copilot uses one SDK client and stdio connection. The registry pins the process working directory to the canonical workspace even when a model query launches the client first. The SDK routes callbacks by native session registration. Each binding owns its event intake and pending operations. Closing a binding detaches the session. Only instance disposal stops the shared client. Shell helpers open another session on that client. If the original client has already been collected, a short-lived cleanup client can delete private temporary history. It cannot accept conversation work.

Both providers keep model selection, permissions and turn interruption scoped to the conversation. A Codex reader that loses its socket checks the managed listener before reporting a local fault. A surviving control connection can interrupt the affected native turn and verify that its writer unloaded. Loss of the managed server, loss of the Copilot SDK connection or failure to prove isolated cleanup triggers instance recovery. The registry collects the old process tree before permitting replacement. Codex drains bindings before stopping the managed server process because the WebSocket listener has no process shutdown operation.

Turn interruption targets one invocation. Session close revokes one binding's admission and collects its callbacks and resources. A dedicated adapter can end the CLI process it owns for that binding. Instance shutdown collects bindings, pending opens and other adapter work before releasing the instance. Forced termination gives up on orderly native settlement and ends the entire instance. [Provider contract](../../rust/crates/forge-provider-api/src/provider.rs)

The [instance registry](../../rust/crates/forge-provider-api/src/registry.rs) keeps model catalogs in memory under the same launch key, even for dedicated processes. Each adapter chooses the native metadata it needs. Codex retains the model's delegation support and invalidates the catalog on account changes or a lost connection. Copilot shares the SDK model list and invalidates it when the SDK generation fails. Claude and Antigravity can populate the workspace catalog from initialization while keeping conversation selections local. A provider without an account change notification can retain its cached choices until host restart.

The settings picker requests the distinct providers selected for the current scope. Harness retains the workspace discovery adapter for settings and new-session model selection until shutdown. Concurrent consumers await the same discovery. A cold lookup can require a native process, while a warm lookup uses the cached result. A failed lookup releases its place for a later attempt. The picker waits for all replies before building the model rows, including when one provider reports an error. [Settings picker](../../lua/forge/views/harness/settings.lua)

### Capability reports

The [capability manifest](../../rust/crates/forge-provider-api/src/capability.rs) distinguishes the registration baseline from a report for one binding. The adapter describes the transport, support, restrictions, implementation method and timing of changes. A reported method can explain why file discovery or event correlation has different limits from a direct native query.

The [capability menu](../../rust/crates/forge-harness/src/session/capabilities.rs) combines the provider report with Forge workflows and session settings. Both pickers show the operation and its limits together, with any workaround in a separate paragraph. An adapter must declare support for optional operations. Undeclared operations appear as unsupported. Forge reports disabled operations separately so users can distinguish a setting or policy from a missing feature.

The report distinguishes a fork of the provider's latest available state from a fork at a specified checkpoint. Live fork support allows the source turn to continue while the provider copies its conversation. The adapter translates the selected source into the provider's native request.

The report lists multiplexing and live fork adoption as separate capabilities. An adapter that supports adoption can transfer the target binding and reader with the copied history. The native history-only path releases its temporary writer before the child resumes. Codex V2 fork restores dynamic tools from history and provides no override for the target's tool list.

## Transport ownership

When a transport or a required event fails, the adapter retains the concrete cause and the stage where it failed. The session notification uses a sanitized explanation. Harness uses the structured failure to decide whether execution can continue. [Execution failures](../../rust/crates/forge-provider-api/src/lifecycle.rs)

At Trace level, Harness records requested setting names before execution, pairs provider requests and responses by operation ID, and identifies incoming events by binding and sequence. Session log inspection includes the same diagnostic text as the writer, which redacts recognized credentials. The bridge records display errors and selected event fields because native messages and tool output can include large or private bodies.

Codex speaks to an app-server, Copilot uses SDK sessions, Claude Code streams JSON through its CLI, and Antigravity uses ACP. The adapter owns the conversation on that transport. A caller that supplies an external peer retains responsibility for the peer's lifetime.

## Sessions

A Forge session can outlive its provider process. The bridge associates the saved native conversation ID with a live binding. Calls and callbacks identify their binding so a delayed event cannot alter a replacement conversation.

Turn startup resolves the owner and thread before dispatch. The dispatch gate serializes admission with a fork that opens that same thread as its destination. Once the turn has a binding and the submission journal records admission, the bridge releases the gate before sending the native request. [Provider bridge](../../rust/crates/forge-harness/src/session/provider/bridge.rs) · [Fork admission](../../rust/crates/forge-harness/src/session/provider/bridge/fork_open.rs)

An interrupted open may already have created a native conversation. The bridge retains the attempt until it can establish the outcome. A confirmed missing conversation is different. For example, if Codex has no saved history for a thread, the adapter starts a fresh thread. Forge still shows the saved transcript, but the model loses the earlier context.

## Runtime observations

Adapters filter routine messages before Harness receives a diagnostic. The [Codex ignore list](../../rust/crates/forge-provider-codex/src/events/notice.rs) matches notification methods before the unknown-event warning. The [Copilot ignore list](../../rust/crates/forge-provider-copilot/src/events/notice.rs) matches message prefixes only within `session.info`, so it cannot suppress MCP failures or policy warnings.

Adapters translate native notices into diagnostics that carry a severity, a failure category when available, and the scope that reported them. Harness forwards them to Neovim as notifications. For known unsupported interactive callbacks, the adapter returns a native rejection and publishes an error diagnostic while keeping the binding available. The diagnostic carries no authority over turn settlement.

Adapters skip optional data they cannot interpret or attribute before publishing ordered events. The stream continues to carry valid updates and the evidence Harness needs to settle the turn.

- Codex skips unattributed text, reasoning and progress updates. A conflicting usage replay leaves the accepted counters and accounting position intact. [Codex normalizer](../../rust/crates/forge-provider-codex/src/events/normalization.rs)
- Copilot logs missing or conflicting diagnostic IDs and keeps reading the subscription. The decoder checks active turn identity when processing a turn-end event. [Copilot intake](../../rust/crates/forge-provider-copilot/src/events/intake.rs)
- Claude Code skips progress with no usable tool ID. A terminal result carries its own identity and error flag. An unrecognized result subtype can leave the outcome unknown. [Claude Code wire decoder](../../rust/crates/forge-provider-claude/src/transport/wire/stdout.rs)
- Antigravity skips malformed child display metadata and decodes the ACP prompt result independently of optional usage. [Antigravity updates](../../rust/crates/forge-provider-antigravity/src/events/mod.rs) · [Antigravity prompt response](../../rust/crates/forge-provider-antigravity/src/transport/response.rs)

An adapter can report an unknown outcome once it has evidence that the addressed execution ended. A missing terminal event leaves the end itself unconfirmed. The owner applies the recovery policy when a concrete failure prevents it from establishing completion, ownership or safe control of the invocation.

Adapters report temporary waits as turn metadata and attach streamed input, progress, and denial details to the tool items they describe. Harness displays waits in the working status and keeps tool details with their transcript entries. [Timeline and status presentation](timeline.md) describes both lifetimes.

## Turn context

[Provider configuration](provider-configuration.md) establishes the model, resources and base instructions. Harness supplies current permissions and task state with the relevant turn. Adapters deliver those sections through native instructions or prompt content according to the protocol. The provider owns agent instructions. Forge keeps child identity in execution and history records and omits it from standing instructions. Acknowledgement of one prompt cannot establish what survives a later context compaction.

## Messages

The adapter associates native input, streamed text and final snapshots with the invocation that produced them. Message identity lets a final snapshot complete streamed text without duplicating it. Native evidence distinguishes a message accepted for delivery from one actually consumed by the model.

That distinction matters when the user steers an active turn. A completion event that predates a later input cannot prove that the provider handled it. Harness uses the adapter's evidence to decide which inputs are settled and which still need delivery.

## Tools and approvals

Adapters route each forwarded request to [Harness permissions](permissions.md) and return the decision to the original invocation. Approvals need no child label. [Main-only tool isolation](child-agents.md#provider-boundaries) uses tool registration or tool-call identity independently of the approval flow. Background commands can outlive the model's foreground response, so their lifecycle remains independently observable.

Adapters separate move destinations from content patches so [checkpoint replay](checkpoints.md) can carry the original contents to the new path. Codex can report a lone line ending for a move without edits. Its adapter converts that separator to an empty patch and preserves any actual hunks.

## Execution and cancellation

Stop targets the exact binding and invocation. The adapter fences further input, interrupts native work and accounts for outstanding sends. The editor can acknowledge cancellation before resource collection finishes. A late interrupt cannot target a successor turn.

A root interruption can end the parent's response while a [native child](child-agents.md#provider-boundaries) still owns execution resources. The adapter must account for outstanding work separately. A child activity record, a tool result containing a handle or the disappearance of a status row cannot release the workspace. If collection fails, the original binding remains responsible for cleanup.

### Failure messages and recovery

A cancelled host call can finish before the adapter receives the interrupt. When the executor reports cancellation before it produces a completion batch, Harness sends a failed tool reply. The adapter still collects the native turn. A missing physical edit acknowledgement or an interrupted commit leaves the effect uncertain and blocks successful collection.

The recovery policy decides how much work to stop before the session owner closes a provider binding. A confirmed refusal before dispatch or a failed turn with a usable binding and a settlement ticket can leave the conversation open. Harness still records the failed exchange, joins outstanding work and commits any ticket before allowing another prompt. Failed cleanup or a missing required acknowledgement prevents reuse. [Recovery policy](../../rust/crates/forge-harness/src/session/recovery.rs)

For a structured quota, context limit, rate limit, authentication or request rejection, Harness can reuse the binding when the settlement ticket carries the matching native terminal failure. The ticket requires covered input, a native conversation checkpoint and successful publication of required execution evidence. A confirmed Codex quota failure can therefore leave the original thread available for the next prompt. The failed prompt remains failed, and replay still requires independent retry authorization and evidence about effects.

The exchange owner coordinates recovery for each provider generation. A failed interrupt, a lost collection result and a closed observation stream can all describe the same failure. The first report starts recovery. Later reports attach to it and can supply the failed turn's resources without extending the deadline. Required host commit failures follow the [session admission boundary](harness.md#execution-recovery).

Adapters classify failures by operation, phase and what may already have changed. Harness uses that evidence to decide whether retrying could duplicate work. Losing a transport alone does not establish that a request failed before execution.

The [foreground collector](../../rust/crates/forge-harness/src/session/state/mod.rs) closes the engine when the failure calls for replacement. [Admission cleanup](../../rust/crates/forge-harness/src/session/state/execution/failure.rs) fences a staged engine when admission leaves native work uncollected. [Configuration writes](../../rust/crates/forge-harness/src/session/state/configuration.rs) fence it when a settings change may have reached the provider without a corresponding host commit. Recovery in that case also needs the result of the pending configuration intent.

The [exchange owner](../../rust/crates/forge-harness/src/session/recovery.rs) can keep the binding, interrupt the active turn, replace the session or block execution. Unconfirmed storage writes and unconfirmed host cleanup block execution for separate reasons. Replacing the provider cannot confirm either. The owner retains the original execution error independently of cleanup.

For session replacement, the [execution registry](../../rust/crates/forge-harness/src/session/provider/session_execution/runtime.rs) drains the old execution and closes the affected binding. A successful close leaves sibling bindings alone. If the binding cannot be collected, Harness requests shutdown of that exact instance.

The [instance registry](../../rust/crates/forge-provider-api/src/registry.rs) uses the same shutdown operation for recovery and normal disposal. It fences the generation, publishes binding loss as a session lifecycle notification and gives the adapter up to 10 seconds for graceful shutdown. Only failed or timed-out collection invokes forceful termination, with a fresh 20-second deadline. The registry checks for surviving host-owned processes as part of collection. Concurrent callers share one attempt even if a waiter leaves. Successful fallback logs a warning and confirms collection. If termination or process cleanup fails, the instance stays unavailable and the registry retains the errors for the caller. A later shutdown can retry.

Each affected session joins the instance's disposal and accounts for any remaining native events with its original binding and reader. The [session recovery state machine](../../rust/crates/forge-harness/src/session/observation_recovery.rs) handles both binding loss and execution errors. Each session settles its own exchange before reopening with its saved native conversation identity and configuration. The registry coordinates replacement acquisition for compatible shared sessions after collection, and the old generation stays fenced. [Harness recovery](harness.md#execution-recovery)

The [Background manager](../../rust/crates/forge-harness/src/generation/manager.rs) also collects an unhealthy retained engine and drains its observer before replacing it.

[Turn cancellation](../../rust/crates/forge-harness/src/session/runner.rs) starts its interrupt warning and deadline when the adapter call begins. A failed or overdue interrupt starts recovery with a bounded attempt to close the affected binding. Host release runs separately and can keep admission fenced after a native answer. Recovery needs proof that the invocation can no longer execute and that its callbacks and effects have been accounted for.

[Session stop](../../rust/crates/forge-harness/src/harness/sessions/stop_session.rs) closes admission for the controller and waits for its work and provider binding to settle before releasing the session lease. The editor uses this operation for both explicit close and worktree handoff. Host shutdown collects all remaining owners.

Diagnostics preserve the provider's explanation when available. If cleanup also fails, the original operation and the collection failure remain distinct. The [protocol trace](../debugging.md#protocol-trace) records operation outcomes separately from user-facing errors.
