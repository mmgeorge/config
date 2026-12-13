# Provider input delivery

Harness commits the admitted turn under its exchange before native dispatch. The session owner keeps the input and native attempt together in memory. Editor reconnects use that owner's current queue. A replacement owner loads any owed inputs by recipient session, and the composer can recall saved authored prompts and attachment paths.

## Trace a submission

Start in `forge-harness/src/service/input_delivery.rs` for input decoding and
`service/command.rs` for submission to the owner. The command FIFO in
`exchange/queue.rs` orders requests. The active command in
`exchange/active_command.rs` can finish as soon as the owner commits a draft to
`SessionInputQueue` in `input/queue.rs`. A retry with the same operation ID and
intent observes the committed result even if the caller missed its reply.

The status predictor and the driver both call `input/readiness.rs` to select
work. A queue edit can invalidate that selection. The queue checks the ID and
revision again when claiming the message. Follow the claim through
`exchange/input_delivery.rs` to the native handoff and
`exchange/input_receipts.rs` to acceptance.

For Ctrl-I, `service/cancellation.rs` and the document use
`input/steering.rs` to select unread user steers, then pending queue entries,
then admitted prompts. Each ID appears once. At acquisition,
`exchange/native_command.rs` asks the owner to drain session events and
recheck the original IDs against a fresh queue snapshot.
`broker/execution/cancellation.rs` requires the running invocation on the
driver's resident exchange. A later steer cannot revive a consumed selection.
An empty selection leaves the invocation running. Ordinary Stop commits in
`exchange/driver/step.rs` and follows its own queue disposition.

## Handoff and Stop

Provider adapters confirm the exact native handoff through `DispatchReporter`. Stop and handoff use the same admission boundary. A Stop that wins before handoff can retract the provisional opening and restore the draft. After handoff, Stop keeps the exchange and interrupts the exact native invocation. The user can explicitly resend a stopped prompt. An expired acknowledgement or a disconnected transport reports its concrete failure. The inability to observe acceptance does not establish that the provider left the input undispatched.

Return `NotConsumed` only when the adapter has positive proof that the attempt cannot be consumed. If Harness has a steer that failed before handoff, it can queue that input for a separate turn. An ordinary follow-up opens its own exchange at admission. A consumed steer stays in the turn that owned its send.

## Acceptance and consumption

`InputPurpose` selects the submission policy. An authored steer needs its
original prompt ID before dispatch. Workflow inputs keep their own receipt
identities. An optional task notice has no follow-up, composer draft, or
task receipt. A declined notice leaves the scheduled task entry intact.

Acceptance proves native admission. Consumption identifies where the model reads a steer. The live owner keeps an accepted steer awaiting consumption until a correlated native user item arrives. The item carries the submission identity and arrives on the admitted invocation. Harness uses the observed placement even when the acknowledgement arrives later. Saved history records accepted steering under its original turn.

The exchange owner selects ready check results and child reports by exchange
identity from the same pending inbox. A deliverable can steer the owning active
turn or travel with the next turn in the open exchange. The admitted invocation
lists the exact pending rows it carries so acceptance can retire them together.
Outstanding producers and unaccepted results keep the exchange open after the
provider turn releases execution.

Before dispatch, the steering claim saves the prepared input and its exchange address in the recipient's pending queue. When the provider accepts the steer, the owner inserts its history row and deletes the pending row in one transaction. The steering row names its admitted turn and original authored prompt, whose text and attachment paths remain available for recall. A correlated consumption observation can update the row's display time.

An aside already has a pending row when it requests steering. Claim that row in
place only if the recipient, ID and original typed session message match. Keep
its position in the live inbox and index it under the accepting exchange.
Verify this path with `aside_steers_its_running_origin`, which holds the mock
turn open until it accepts both the aside and a subsequent user steer.

- **Codex** acknowledges input through the native `turn/start` or `turn/steer` response. The adapter sends an attempt-specific `clientUserMessageId` and reports consumption from the matching native `userMessage.clientId`.
- **Copilot** prepares initial turns in [provider/prompt.rs](../../rust/forge/crates/forge-provider-copilot/src/provider/prompt.rs) and immediate steering in [provider/steer.rs](../../rust/forge/crates/forge-provider-copilot/src/provider/steer.rs). Both use [input.rs](../../rust/forge/crates/forge-provider-copilot/src/input.rs) to record recovery evidence and hand the message to the SDK writer. Copilot acknowledges input when `session.send` returns its native message ID. It reports consumption from the root `user.message` with that ID.
- **Claude Code** acknowledges input when the CLI's `command_lifecycle` reports the frame UUID as queued or later. The `started` observation identifies a steer that joins the next model request. The adapter publishes it before the output on that invocation, including when a queued steer starts a second CLI turn.
- **Antigravity** acknowledges a root prompt at its first correlated root-turn activity or successful terminal reply. It acknowledges a steer when the agent replies to the request the steer interrupted, and reports the steer's consumption before the first output that follows the reply in progress at that point. See [ACP](#acp).
- **Mock** acknowledges at its local acceptance boundary and emits a user item for each consumed steer before its held response begins.

### ACP

Antigravity's ACP v1 `session/prompt` call responds at turn completion. Root-turn activity identifies early acceptance after the root prompt reaches the native transport. Unsolicited notice, usage, mode, and configuration updates supply no acceptance evidence.

A steer is another `session/prompt` call on that session; ACP v1 has no steer method. Antigravity 1.5 and later hands the running turn to the steer: it answers the request the steer interrupted at once, with `end_turn` and no usage, and keeps working in the same turn under the steer's request. The last open request's reply ends the turn and carries usage for all of it. The adapter therefore:

- accepts a steer when the request it interrupted replies, so `turn_steer` returns at the handoff instead of at turn end. A steer published after every open request already replied has no handoff, and its own reply accepts it;
- reports the steer's consumption before the first output after the reply that was streaming at the handoff ends with `usage_update`, because Antigravity reads a steer at its next model reply and sends no user message for it. If no such output arrives, the steer's own reply places it;
- ends the turn with the latest reply's stop reason and records that reply's usage on the turn.

The adapter keeps native message boundaries and uses exact transcript evidence when it can split an anonymous reply.

## Recovery and replacement

After owner loss, the replacement settles unfinished turns and exchanges from their stored rows. The old opening and committed activity remain in history. Eligible check results, child reports, question answers, and steering use the next exchange. Their owning operations write each owed input to `pending_messages`. Positive native acceptance removes the addressed queue row. A crash between native acceptance and that delete can repeat the send. [Check recovery](architecture/project-checks.md#exchange-completion)

Live turn replacement uses the typed input collected by the current owner for that exact invocation. It retains the selected steering attachments and generated context in memory until the successor is admitted. [Harness recovery](architecture/harness.md#tasks-and-recovery)

When the user selects an unsent draft for a live replacement, the transfer saves its prepared input before removing it from the editor queue. The successor records the adopted draft when it confirms acceptance. Stop retires the addressed pending steering for the stopped exchange and the editor presents any drafts returned by the handoff boundary.

## Attachments

Prompt editors capture ordered source paths separately from authored text. Harness resolves relative paths against the destination workspace and saves absolute paths with the authored prompt or owning review annotation. Send and Retry resolve each current source path. Providers that require inline content read the file at handoff. Text-based question, feedback, and child delivery can include escaped source references in the owning message. When a submit or queue edit includes an unavailable source, Forge warns with the path and cause and keeps the text and available attachments.

Parse a leading skill selector from the authored body before adding source excerpts
or other generated context. Ordinary requests and Ask use the provider's existing
skill dispatch. A review or reply that combines authored entries preserves each
entry's skill instruction in the context sent to its destination.

## Add a provider

Render the turn with `PromptRequest::blocks` for the provider's context channel. Prepend each selected context block and append the user's own words from `TurnInput::user_input`. Honor open-time system instructions and let Harness own context delivery and continuation policy. Report native handoff through `DispatchReporter` and return `InputAcceptance` only for matching native evidence. An adapter that supports steering also reports the matching consumption boundary on the original invocation. [Turn context](architecture/providers.md#turn-context)

## Verification and diagnostics

Use focused native adapter fixtures in `forge-providers` for handoff, native rejection, acknowledgement loss, and consumption. Use `MockProvider` in `forge-harness` to verify the owner preserves the opening across a crash, requires explicit resend, can recover generated work, and settles Stop on either side of handoff. Diagnostics retain the operation and typed failure category without exposing private transport payloads. [Build and test procedure](building-and-testing.md)
