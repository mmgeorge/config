# Provider input delivery

Harness saves an admitted input under its owning exchange and turn before dispatch. The session owner manages the live queue and matches each native attempt to its admitted input. Editor reconnects use that owner's current queue. A new owner starts with an empty queue, and the composer can recall saved authored prompts and attachment paths.

## Handoff and Stop

Provider adapters confirm the exact native handoff through `DispatchReporter`. Stop and handoff use the same admission boundary. A Stop that wins before handoff can retract the provisional opening and restore the draft. After handoff, Stop keeps the exchange and interrupts the exact native invocation. Any resend requires a user action. An expired acknowledgement or a disconnected transport reports its concrete failure. The inability to observe acceptance does not establish that the provider left the input undispatched.

Return `NotConsumed` only when the adapter has positive proof that the attempt cannot be consumed. If Harness has a steer that failed before handoff, it can queue that input for a separate turn. An ordinary follow-up opens its own exchange at admission. A consumed steer stays in the turn that owned its send.

## Acceptance and consumption

Acceptance proves native admission. Consumption identifies where the model reads a steer. Harness keeps an accepted steer awaiting consumption until a correlated native user item arrives. The item carries the submission identity and arrives on the admitted invocation. Harness uses its source position even when the acknowledgement arrives later. An accepted steer can remain unconfirmed when the turn ends without a consumption report.

- **Codex** acknowledges input through the native `turn/start` or `turn/steer` response. The adapter sends an attempt-specific `clientUserMessageId` and reports consumption from the matching native `userMessage.clientId`.
- **Copilot** acknowledges input when `session.send` returns its native message ID. It reports consumption from the root `user.message` with that ID.
- **Claude Code** acknowledges input when the CLI's `command_lifecycle` reports the frame UUID as queued or later. The `started` observation identifies a steer that joins the next model request. The adapter publishes it before the output on that invocation, including when a queued steer starts a second CLI turn.
- **Antigravity** acknowledges a root prompt at its first correlated root-turn activity or successful terminal reply. It reports steer consumption from that steer request's own non-cancelled reply.
- **Mock** acknowledges at its local acceptance boundary and emits a user item for each consumed steer before its held response begins.

### ACP

Antigravity's ACP v1 `session/prompt` call responds at turn completion. Root-turn activity identifies early acceptance after the root prompt reaches the native transport. Unsolicited notice, usage, mode, and configuration updates supply no acceptance evidence. A steer is another `session/prompt` call on that session. The original prompt can keep streaming after the steer reply, so the adapter keeps native message boundaries and uses exact transcript evidence when it can split an anonymous reply.

## Recovery and replacement

After restart, a persisted admitted turn without terminal evidence settles as interrupted. Its opening and observed activity remain in history. User resend is explicit. Pending check results, child reports, and task continuations recover under their workflow owners. Collected check results can be delivered again to an unfinished exchange regardless of acknowledgement. Exchange completion or Stop retirement ends eligibility. [Check recovery](architecture/project-checks.md#exchange-completion)

Live turn replacement uses the owning typed request and its selected input. An explicitly selected continuation uses the admitted input recorded with its turn. Both retain the exact steer attachments and generated context they include. [Harness recovery](architecture/harness.md#tasks-and-recovery)

## Attachments

Prompt editors capture ordered source paths separately from authored text. Harness resolves relative paths against the destination workspace and saves absolute paths with the authored prompt or owning review annotation. Send and Retry resolve each current source path. Providers that require inline content read the file at handoff. Text-based question, feedback, and child delivery can include escaped source references in the owning message. When a source is unavailable, the owning operation reports its path.

Parse a leading skill selector from the authored body before adding source excerpts
or other generated context. Ordinary requests and Ask use the provider's existing
skill dispatch. A review or reply that combines authored entries preserves each
entry's skill instruction in the context sent to its destination.

## Add a provider

Render the turn with `PromptRequest::blocks` for the provider's context channel. Prepend each selected context block and append the user's own words from `TurnInput::user_input`. Honor open-time system instructions and let Harness own context delivery and continuation policy. Report native handoff through `DispatchReporter` and return `InputAcceptance` only for matching native evidence. An adapter that supports steering also reports the matching consumption boundary on the original invocation. [Turn context](architecture/providers.md#turn-context)

## Verification and diagnostics

Use focused native adapter fixtures in `forge-providers` for handoff, native rejection, acknowledgement loss, and consumption. Use `MockProvider` in `forge-harness` to verify the owner preserves the opening across a crash, requires explicit resend, can recover generated work, and settles Stop on either side of handoff. Diagnostics retain the operation and typed failure category without exposing private transport payloads. [Build and test procedure](building-and-testing.md)
