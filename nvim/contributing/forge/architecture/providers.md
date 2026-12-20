# Providers

[Harness](harness.md) owns session policy, user input and recovery. Provider adapters translate native conversations into a common stream of messages, tools, usage and outcomes. This lets the editor present one [timeline](timeline.md) while retaining differences in what each backend supports.

## Provider contract and ownership

The [registry](../../../rust/forge/crates/forge-providers/src/registry.rs) supplies identities, launch defaults and declared capabilities without starting a provider. The bridge connects Harness to each provider runtime. A live binding records the capabilities negotiated for that conversation, which can differ from the catalog.

The adapter owns native requests and interprets their replies. The shared turn runner collects the worker and its resources before publishing a terminal result. The scripted mock uses the same contract in process.

The host acquires native instances through one registry for interactive sessions, Background, utility work and workspace discovery. An adapter that supports independent termination can share an instance across compatible launches. Forge matches provider identity, launch arguments, state root and workspace. Each conversation owns a separate binding and event reader. Closing a binding drains that binding's callbacks. Host shutdown collects shared instances after the conversation owners finish.

### Capability reports

The [capability manifest](../../../rust/forge/crates/forge-provider-api/src/capability.rs) distinguishes the registration baseline from a report for one binding. The adapter describes the transport, support, restrictions, implementation method and timing of changes. A reported method can explain why file discovery or event correlation has different limits from a direct native query.

The [menu projection](../../../rust/forge/crates/forge-harness/src/provider/capability_menu.rs) combines the provider report with Forge-owned workflows and their effective settings. The read-only Capabilities tab and the standalone picker share that projection. A registration report does not establish which operations a particular session negotiated. Support for an operation also leaves per-role restrictions and user settings in force.

The report distinguishes a fork of the provider's latest available state from a fork at a specified checkpoint. Live fork support allows the source turn to continue while the provider copies its conversation. The adapter translates the selected source into the provider's native request.

The report also lists multiplexing, independent termination and live fork adoption individually. The four native adapters use dedicated allocation. An adapter that supports adoption can transfer the target binding and reader with the copied history. The native history-only path releases its temporary writer before the child resumes. Codex V2 fork restores dynamic tools from history and provides no override for the target's tool list.

## Transport ownership

When an adapter loses observation, it attaches the failing operation or event stage and retains the typed source. The [observation formatter](../../../rust/forge/crates/forge-provider-api/src/lifecycle.rs) carries normalized provider explanations into the session notification. Recovery uses the structured classification.

At Trace level, Harness records requested setting names before execution, pairs provider requests and responses by operation ID, and identifies incoming events by binding and sequence. Session log inspection includes the same diagnostic text as the writer, which redacts recognized credentials. The bridge records display errors and selected event fields because native messages and tool output can include large or private bodies.

Codex speaks to an app-server, Copilot uses SDK sessions, Claude Code streams JSON through its CLI, and Antigravity uses ACP. The adapter owns the conversation on that transport. A caller that supplies an external peer retains responsibility for the peer's lifetime.

## Sessions

The [Codex normalizer](../../../rust/forge/crates/forge-provider-codex/src/events/normalization.rs) rejects individual optional observations before updating the affected state. A malformed reasoning index, for example, leaves the turn address available for the next notification. A conflicting usage replay leaves the accepted counters and the thread's accounting position intact. The adapter publishes a scoped warning and keeps reading. Failure to prove execution ownership, deliver required events or establish the terminal outcome still enters recovery.

A Forge session can outlive its provider process. The bridge associates the saved native conversation ID with a live binding. Calls and callbacks identify their binding so a delayed event cannot alter a replacement conversation.

An interrupted open may already have created a native conversation. The bridge retains the attempt until it can establish the outcome. A confirmed missing conversation is different. For example, if Codex has no saved history for a thread, the adapter starts a fresh thread. Forge still shows the saved transcript, but the model loses the earlier context.

## Runtime observations

Adapters filter routine messages before Harness receives a diagnostic. The [Codex ignore list](../../../rust/forge/crates/forge-provider-codex/src/events/notice.rs) matches notification methods before the unknown-event warning. The [Copilot ignore list](../../../rust/forge/crates/forge-provider-copilot/src/events/notice.rs) matches message prefixes only within `session.info`, so it cannot suppress MCP failures or policy warnings.

Adapters translate native notices into diagnostics that carry a severity, a failure category when available, and the scope that reported them. Harness forwards them to Neovim as notifications. For known unsupported interactive callbacks, the adapter returns a native rejection and publishes an error diagnostic while keeping the binding available. The diagnostic carries no authority over turn settlement.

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

The [recovery policy](../../../rust/forge/crates/forge-harness/src/exchange/recovery.rs) decides how much work to stop before the broker closes a provider binding. A confirmed refusal before dispatch or a failed turn with a usable binding and a settlement ticket can leave the conversation open. Harness still records the failed exchange, joins outstanding work and commits any ticket before allowing another prompt. Failed cleanup or a missing required acknowledgement prevents reuse.

The exchange owner coordinates recovery for each provider generation. A failed interrupt, a lost collection result and a closed observation stream can all describe the same failure. The first report starts recovery. Later reports attach to it and can supply the failed turn's resources without extending the deadline. Storage failure closes execution because replacing the provider cannot restore missing history.

Adapters classify failures by operation, phase and what may already have changed. Harness uses that evidence to decide whether retrying could duplicate work. Losing a transport alone does not establish that a request failed before execution.

Diagnostics preserve the provider's explanation when available. If cleanup also fails, the original operation and the collection failure remain distinct. The [protocol trace](../debugging.md#protocol-trace) records operation outcomes separately from user-facing errors.
