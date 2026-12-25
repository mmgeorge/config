# Providers

Harness handles session policy, user input and recovery. Provider adapters translate native threads into a common stream of messages, tools, usage and outcomes. This lets the editor present one timeline while retaining differences in what each provider supports. [Harness](harness.md) · [Timeline](timeline.md)

## Provider contract and ownership

The registry supplies identities, launch defaults and declared capabilities without starting a provider. Harness opens a binding for each provider thread through the provider bindings crate. The binding records the thread's capabilities. A lease keeps the selected native instance available while bindings use it. [Provider registry](../../rust/crates/forge-providers/src/registry.rs) · [Provider bindings](../../rust/crates/forge-provider-bindings/src/lib.rs)

The adapter translates native requests, events and results. Codex, Copilot, Claude Code and Antigravity use the shared provider runtime to retain typed operations and their results. A repeated request with the same operation ID waits for or reads the original result. Opening a binding transfers its event stream once. Closing admission blocks new work across common operations and adapter-specific queries. The adapter stops native event producers and joins its workers. `RetainedTurn` holds the native result until the adapter collects the invocation's resources. Harness then applies the result and settles the exchange. [Retained operations](../../rust/crates/forge-provider-runtime/src/operations.rs) · [Native turn](../../rust/crates/forge-provider-runtime/src/turn_runner.rs) · [Host settlement](../../rust/crates/forge-harness/src/session/exchange/finish.rs)

The instance registry allocates native instances for interactive sessions, Background, utility work and workspace discovery. It matches provider identity, launch arguments, state root and workspace. Each binding has a separate event reader. Before sending a request, the handle checks that its binding and instance still admit work. Codex and Copilot each share instances across sessions with matching launch keys. Claude and Antigravity allocate dedicated instances. A shared instance can stay available for another binding after a thread closes, and the host collects it at shutdown.

Codex opens a separate WebSocket for each binding on the shared app-server. The binding has its own reader for the native thread and its callbacks. Closing a managed binding unsubscribes its thread and checks writer release before dropping the socket. A caller-supplied server remains under its caller's control.

Copilot uses one SDK client and stdio connection. The registry pins the process working directory to the canonical workspace even when a model query launches the client first. The SDK routes callbacks by native session registration. Each binding owns its event intake and pending operations. Closing a binding detaches the session. Only instance disposal stops the shared client. Shell helpers open another session on that client. If the original client has already been collected, a short-lived cleanup client can delete private temporary history. It cannot start or resume a turn.

Both providers keep model selection, permissions and turn interruption scoped to the thread. A Codex reader that loses its socket checks the managed listener before reporting a local fault. A surviving control connection can interrupt the affected native turn and verify that its writer unloaded. Loss of the managed server, loss of the Copilot SDK connection or failure to prove isolated cleanup triggers instance recovery. The registry collects the old process tree before permitting replacement. Codex drains bindings before stopping the managed server process because the WebSocket listener has no process shutdown operation.

Turn interruption targets one invocation. Session close revokes one binding's admission and collects its callbacks and resources. A dedicated adapter can end the CLI process it owns for that binding. Instance shutdown collects bindings, pending opens and other adapter work before releasing the instance. Forced termination gives up on orderly native settlement and ends the entire instance. [Provider contract](../../rust/crates/forge-provider-api/src/provider.rs)

The [instance registry](../../rust/crates/forge-provider-api/src/registry.rs) keeps model catalogs in memory under the same launch key, even for dedicated processes. Each adapter chooses the native metadata it needs. Codex retains the model's delegation support and invalidates the catalog on account changes or a lost connection. Copilot shares the SDK model list and invalidates it when the SDK client fails. Claude and Antigravity can populate the workspace catalog from initialization while keeping each thread's selection local. A provider without an account change notification can retain its cached choices until host restart.

The settings picker requests the distinct providers selected for the current scope. Harness retains the workspace discovery adapter for settings and new-session model selection until shutdown. Concurrent consumers await the same discovery. A cold lookup can require a native process, while a warm lookup uses the cached result. A failed lookup releases its place for a later attempt. The picker waits for all replies before building the model rows, including when one provider reports an error. [Settings picker](../../lua/forge/views/harness/settings.lua)

### Capability reports

The [capability manifest](../../rust/crates/forge-provider-api/src/capability.rs) distinguishes the registration baseline from a report for one binding. The adapter describes the transport, support, restrictions, implementation method and timing of changes. A reported method can explain why file discovery or event correlation has different limits from a direct native query.

The [capability menu](../../rust/crates/forge-harness/src/session/capabilities.rs) combines the provider report with Forge workflows and session settings. Both pickers show the operation and its limits together, with any workaround in a separate paragraph. An adapter must declare support for optional operations. Undeclared operations appear as unsupported. Forge reports disabled operations separately so users can distinguish a setting or policy from a missing feature.

The report distinguishes a fork of the provider's latest available state from a fork at a specified checkpoint. Live fork support allows the source turn to continue while the provider copies its thread. The adapter translates the selected source into the provider's native request.

The report lists multiplexing and live fork adoption as separate capabilities. An adapter that supports adoption can transfer the target binding and reader with the copied history. The native history-only path releases its temporary writer before the child resumes. Codex V2 fork restores dynamic tools from history and provides no override for the target's tool list.

## Transport ownership

When a transport or a required event fails, the adapter retains the concrete cause and the stage where it failed. The session notification uses a sanitized explanation. Harness uses the structured failure to decide whether execution can continue. [Execution failures](../../rust/crates/forge-provider-api/src/lifecycle.rs)

At Trace level, Harness records requested setting names before execution, pairs provider requests and responses by operation ID, and identifies incoming events by binding and sequence. Session log inspection includes the same diagnostic text as the writer, which redacts recognized credentials. The bridge records display errors and selected event fields because native messages and tool output can include large or private bodies.

Codex speaks to an app-server, Copilot uses SDK sessions, Claude Code streams JSON through its CLI, and Antigravity uses ACP. The adapter manages the native thread on that transport. A caller that supplies an external peer retains responsibility for the peer's lifetime.

## Sessions

A Forge session can outlive its provider process. It has one logical root thread, and the provider runtime keeps that thread's handle and event queue together. The adapter associates the stored native resume ID with a live binding. Calls and callbacks carry the binding identity, so a delayed event cannot alter a replacement thread. [Provider threads](../../rust/crates/forge-harness/src/session/provider/threads.rs)

Turn startup resolves the thread and validates the submission. The thread's send lock serializes prompt admission with any fork opening that thread as its destination. Once the submission begins a send, Harness releases the send lock before awaiting the adapter. Configuration, close and shutdown can then progress while the provider answers. [Prompt send](../../rust/crates/forge-harness/src/session/provider/bindings.rs) · [Fork open](../../rust/crates/forge-harness/src/session/provider/bindings/fork_open.rs)

An interrupted open may already have created a native thread. Harness retains the attempt until it can establish the outcome. If Codex confirms that its thread history is missing, the adapter starts a fresh thread. Forge still shows the saved transcript, but the model loses the earlier context.

## Provider events

Adapters filter routine messages before Harness receives a diagnostic. The [Codex ignore list](../../rust/crates/forge-provider-codex/src/events/notice.rs) matches notification methods before the unknown-event warning. The [Copilot ignore list](../../rust/crates/forge-provider-copilot/src/events/notice.rs) matches message prefixes only within `session.info`, so it cannot suppress MCP failures or policy warnings.

Adapters translate native notices into diagnostics that carry a severity, a failure category when available, and the scope that reported them. Harness sends them to Neovim as provider events. For known unsupported interactive callbacks, the adapter returns a native rejection and sends an error diagnostic while keeping the binding available. The diagnostic carries no authority over turn settlement.

Adapters skip optional data they cannot interpret or attribute before forwarding ordered events. The stream continues to carry valid updates and the evidence Harness needs to settle the turn.

- Codex skips unattributed text, reasoning and progress updates. A conflicting usage replay leaves the accepted counters and accounting position intact. [Codex normalizer](../../rust/crates/forge-provider-codex/src/events/normalization.rs)
- Copilot logs missing or conflicting diagnostic IDs and keeps reading the subscription. The decoder checks active turn identity when processing a turn-end event. [Copilot intake](../../rust/crates/forge-provider-copilot/src/events/intake.rs)
- Claude Code skips progress with no usable tool ID. A terminal result carries its own identity and error flag. An unrecognized result subtype can leave the outcome unknown. [Claude Code wire decoder](../../rust/crates/forge-provider-claude/src/transport/wire/stdout.rs)
- Antigravity skips malformed child display metadata and decodes the ACP prompt result independently of optional usage. [Antigravity updates](../../rust/crates/forge-provider-antigravity/src/events/mod.rs) · [Antigravity prompt response](../../rust/crates/forge-provider-antigravity/src/transport/response.rs)

An adapter can report an unknown outcome once it has evidence that the invocation ended. A missing terminal event leaves the end itself unconfirmed. The session applies its recovery policy if it cannot confirm the end of the invocation or collect its remaining work.

Adapters report temporary waits as turn metadata and attach streamed input, progress, and denial details to the tool items they describe. Harness displays waits in the working status and keeps tool details with their transcript entries. [Timeline and status](timeline.md) describes both lifetimes.

The [thread loop](../../rust/crates/forge-harness/src/session/provider/threads/thread/thread_loop.rs) receives native events and tool callbacks in a single queue. When the last callback finishes, the loop counts the events still waiting. It forwards those events before the turn reply so the session sees the final approval decision. Later child events do not delay that reply. When Stop releases an abandoned exchange, the thread loop queues that release behind the terminal event so the session can still read the provider's checkpoint. [Thread output](../../rust/crates/forge-harness/src/session/provider/threads/thread/thread_loop/output.rs)

## Turn context

[Provider configuration](provider-configuration.md) establishes the model, resources and base instructions. Harness supplies current permissions and task state with the relevant turn. Adapters deliver those sections through native instructions or prompt content according to the protocol. The provider owns agent instructions. Forge keeps child identity in execution and history records and omits it from standing instructions. Acknowledgement of one prompt cannot establish what survives a later context compaction.

Codex appends changed Forge context and the input note as a developer message before starting the turn. If the runtime lacks `thread/inject_items`, the adapter includes the context in the user input. Harness decides which context sections still need to reach the thread. [Codex developer messages](../../rust/crates/forge-provider-codex/src/developer_messages.rs)

## Messages

The adapter associates native input, streamed text and final snapshots with the invocation that produced them. Message identity lets a final snapshot complete streamed text without duplicating it. The adapter reports whether the provider accepted a send and whether the model consumed the input.

That distinction matters when the user steers an active turn. A terminal event that predates a later input cannot prove that the provider handled it. Harness uses the adapter's evidence to decide which inputs are settled and which still need to be sent.

## Tools and approvals

Adapters route each forwarded request to [Harness permissions](permissions.md) and return the decision to the original invocation. Approvals need no child label. [Main-only tool isolation](child-agents.md#provider-boundaries) uses tool registration or tool-call identity independently of the approval flow. Background commands can outlive the model's turn. The adapter tracks their status independently.

Adapters separate move destinations from content patches so [checkpoint replay](checkpoints.md) can carry the original contents to the new path. Codex can report a lone line ending for a move without edits. Its adapter converts that separator to an empty patch and preserves any actual hunks.

## Execution and cancellation

Stop targets the exact binding and invocation. The adapter fences further input, interrupts native work and accounts for outstanding sends. The editor can acknowledge cancellation before resource collection finishes. A late interrupt cannot target a successor turn.

Claude and Antigravity install a retained collector and reserve the invocation's settlement record before the runtime lets the prompt reach the native worker. Acceptance, native start and final settlement have separate evidence. The settlement record keeps the covered input, rejected attempts and event watermark with the collected result. Claude withdraws unanswered requests through its native protocol. Antigravity collects pending steering replies before recording final settlement. [Prompt admission](../../rust/crates/forge-provider-runtime/src/prompt.rs) · [Settlement](../../rust/crates/forge-provider-runtime/src/settlement.rs)

A root interruption can end the parent's response while a [native child](child-agents.md#provider-boundaries) still owns execution resources. The adapter must account for outstanding work separately. A child activity record, a tool result containing a handle or the disappearance of a status row cannot release the workspace. If collection fails, the original binding remains responsible for cleanup.

### Failure messages and recovery

A cancelled host call can finish before the adapter receives the interrupt. When the tool reports cancellation before returning its results, Harness sends a failed tool reply. The adapter still collects the native turn. A missing file edit acknowledgement or an interrupted write can leave workspace changes unknown and prevent successful collection.

The recovery policy decides which work the session must collect. A confirmed refusal before sending or a failed turn with a usable binding and a settlement ticket can leave the thread open. Harness still records the failed exchange, joins outstanding work and acknowledges any settlement ticket before allowing another prompt. Failed cleanup or a missing required acknowledgement prevents reuse. [Recovery policy](../../rust/crates/forge-harness/src/session/recovery.rs)

For a structured quota, context limit, rate limit, authentication or request rejection, Harness can reuse the binding when the settlement ticket carries the matching native terminal failure. That reuse path requires input coverage, a native thread checkpoint and the required turn evidence reaching the session. A confirmed Codex quota failure can therefore leave the original thread available for the next prompt. Retrying that failed turn requires explicit retry permission. Harness rejects retry after model output, tool activity or other recorded changes that could make the retry duplicate work. [Turn evidence](../../rust/crates/forge-harness/src/session/provider/threads/thread/thread_loop/turn_evidence.rs) · [Turn report](../../rust/crates/forge-harness/src/session/provider/turn_report.rs)

The session loop coordinates recovery for the affected provider and event queue. A failed interrupt, a lost collection result and a closed event stream can all describe the same failure. The first report starts recovery. Later reports join it and can supply the failed turn's resources without extending the deadline. Required history write failures can block further work. [Harness recovery](harness.md#execution-recovery)

Adapters classify failures by operation, phase and what may already have changed. Harness uses that evidence to decide whether retrying could duplicate work. Losing a transport alone does not establish that a request failed before execution.

When a failure requires a replacement, Harness collects the active invocation and closes the affected thread. If an interrupted start leaves uncollected work, admission cleanup blocks work on that thread. Configuration writes can also block a binding when the provider may have applied settings that Forge could not save. Recovery then needs the outcome of the pending configuration change. [Turn failure](../../rust/crates/forge-harness/src/session/exchange/failure.rs) · [Provider settings](../../rust/crates/forge-harness/src/session/provider_settings/native.rs)

The recovery policy can keep the binding, interrupt the active turn, replace the provider thread or block new work. An unconfirmed storage write requires storage evidence, and unconfirmed cleanup requires evidence about the original host operation. The session retains the original failure separately from any cleanup errors. [Recovery decisions](../../rust/crates/forge-harness/src/session/recovery.rs)

During replacement, the provider runtime drains the old thread and closes its binding. A successful close leaves sibling bindings alone. If the binding cannot be collected, Harness requests shutdown of that exact instance. [Provider threads](../../rust/crates/forge-harness/src/session/provider/threads.rs)

The [instance registry](../../rust/crates/forge-provider-api/src/registry.rs) uses the same shutdown operation for recovery and normal disposal. It blocks new work on the affected instance, notifies sessions about the lost binding and gives the adapter up to 10 seconds for graceful shutdown. Only failed or timed-out collection invokes forceful termination, with a fresh 20-second deadline. The registry checks for surviving host-owned processes as part of collection. Concurrent callers share one attempt even if a waiter leaves. Successful fallback logs a warning and confirms collection. If termination or process cleanup fails, the instance stays unavailable and the registry retains the errors for the caller. A later shutdown can retry.

Each affected session joins the instance's disposal and drains remaining native events through the original binding and reader. The restart path handles both binding loss and failures that require a new thread. Each session settles its exchange before reopening with its stored native thread identity and configuration. The registry coordinates replacement for compatible shared sessions once it has collected the previous instance. [Session restart](../../rust/crates/forge-harness/src/session/provider/recovery.rs) · [Harness recovery](harness.md#execution-recovery)

A Background session closes an unhealthy thread and drains its event queue before installing the replacement queue. [Background session](../../rust/crates/forge-harness/src/background/session.rs)

Turn cancellation starts its interrupt warning and deadline when the adapter call begins. A failed or overdue interrupt starts recovery with a bounded attempt to close the affected binding. Host cleanup runs separately and can block further work after a native reply. The session needs evidence that the invocation has ended and that its callbacks and writes have been accounted for. [Stop cleanup](../../rust/crates/forge-harness/src/session/run/stop_provider.rs)

Session stop blocks new work and waits for the session's work and provider binding to settle before releasing its lease. The editor uses this operation for both explicit close and worktree handoff. Host shutdown collects all remaining sessions. [Session stop](../../rust/crates/forge-harness/src/harness/sessions/stop_session.rs)

Diagnostics preserve the provider's explanation when available. If cleanup also fails, the original operation and the collection failure remain distinct. The [protocol trace](../debugging.md#protocol-trace) records operation outcomes separately from user-facing errors.
