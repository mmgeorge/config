# Providers

[Harness](harness.md) owns session policy, user input and recovery. Provider adapters translate native conversations into a common stream of messages, tools, usage and outcomes. This lets the editor present one [timeline](timeline.md) while retaining differences in what each backend supports.

## Provider contract and ownership

The [registry](../../../rust/forge/crates/forge-providers/src/registry.rs) supplies identities, launch defaults and declared capabilities without starting a provider. The bridge connects Harness to each provider runtime. A live binding records the capabilities negotiated for that conversation, which can differ from the catalog.

The adapter owns native requests and interprets their replies. The shared turn runner collects the worker and its resources before publishing a terminal result. The scripted mock uses the same contract in process.

## Transport ownership

Codex speaks to an app-server, Copilot uses SDK sessions, Claude Code streams JSON through its CLI, and Antigravity uses ACP. The adapter owns the conversation on that transport. A caller that supplies an external peer retains responsibility for the peer's lifetime.

## Sessions

A Forge session can outlive its provider process. The bridge associates the saved native conversation ID with a live binding. Calls and callbacks identify their binding so a delayed event cannot alter a replacement conversation.

An interrupted open may already have created a native conversation. The bridge retains the attempt until it can establish the outcome. A confirmed missing conversation is different. For example, if Codex has no saved history for a thread, the adapter starts a fresh thread. Forge still shows the saved transcript, but the model loses the earlier context.

## Turn context

[Provider configuration](provider-configuration.md) establishes the model, resources and base instructions. Harness supplies current permissions, task state and child identity with the relevant turn. Adapters deliver those sections through native instructions or prompt content according to the protocol. Acknowledgement of one prompt cannot establish what survives a later context compaction.

## Messages

The adapter associates native input, streamed text and final snapshots with the invocation that produced them. Message identity lets a final snapshot complete streamed text without duplicating it. Native evidence distinguishes a message accepted for delivery from one actually consumed by the model.

That distinction matters when the user steers an active turn. A completion event that predates a later input cannot prove that the provider handled it. Harness uses the adapter's evidence to decide which inputs are settled and which still need delivery.

## Tools and approvals

Adapters identify the native tool invocation behind each request. Harness applies [permissions](permissions.md) and returns a decision to that invocation. Tool output and execution evidence stay attached to the originating item. Background commands can outlive the model's foreground response, so their lifecycle remains independently observable.

Adapters separate move destinations from content patches so [checkpoint replay](checkpoints.md) can carry the original contents to the new path. Codex can report a lone line ending for a move without edits. Its adapter converts that separator to an empty patch and preserves any actual hunks.

## Execution and cancellation

Stop targets the exact binding and invocation. The adapter fences further input, interrupts native work and accounts for outstanding sends. The editor can acknowledge cancellation before resource collection finishes. A late interrupt cannot target a successor turn.

When a root interrupt cannot reach active children, Harness terminates their bindings. Closing a Codex binding this way disconnects the active turn. The adapter retains that disconnect as context for cancellation. A separate shutdown failure keeps the child's execution slot reserved and blocks task resume until cleanup succeeds.

### Failure messages and recovery

Adapters classify failures by operation, phase and what may already have changed. Harness uses that evidence to decide whether retrying could duplicate work. Losing a transport alone does not establish that a request failed before execution.

Diagnostics preserve the provider's explanation when available. If cleanup also fails, the original operation and the collection failure remain distinct. The [protocol trace](../debugging.md#protocol-trace) records operation outcomes separately from user-facing errors.
