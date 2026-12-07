# Provider submissions

A send that times out does not prove the provider rejected the input, so resending it can run the same request twice, and dropping it can lose the user's message. Forge therefore records each input in a durable journal before dispatch, and treats an unconfirmed send as uncertain rather than failed. This prevents silent input loss within the recorded disk and protocol limits. It does not promise exactly-once remote execution, because no provider exposes a demonstrated idempotent submission API.

This reference explains what counts as acceptance for each provider, and how to add one. For retrying failed requests, see [Provider retries](provider-retries.md).

## Journal states

For an uncertain delivery, correlate `provider.acceptance_uncertain` with the exchange, invocation, and submission IDs. It records the journal state at the host's decision without logging recovery tokens. `provider.checkpoint_wait_failed` identifies a baseline that did not release before dispatch. Copilot's `provider.input_delivery_failed` distinguishes an SDK send failure, a reply without a usable message ID, a receipt write failure, and a closed acceptance channel. It records the attempt ID for journaled input, elapsed time, and a failure category rather than the prompt, reply, or SDK error message. These diagnostic events do not authorize replay.

`provider/submission.rs` owns `provider-submissions.sqlite3` under the current Harness `state/vN/` directory, using WAL and FULL synchronous commits and retaining that version's lifetime lease. It keeps its own connection and commit path, separate from the history writer that serves `harness.sqlite3`. It stays enabled when tracing is disabled. Root admission saves the complete typed input before acknowledging the composer, and live steering saves its input before entering the active-turn queue. Child and Background requests use the same journal with their own owner identity.

The journal publishes each committed record to its live submission and shares
that record with diagnostics. For grouped acceptance, one transaction commits
the current submission and its included inputs. The journal publishes the
current record followed by the included records before waking any waiter.

Owner-targeted steering is registered with the shared session execution engine before dispatch. The adapter returns direct `InputAcceptance` from `turn_start` or typed steering acceptance from `turn_steer`, independently of the later canonical `Turn.Completed` event. Its 30-second acknowledgment deadline produces an uncertain-delivery error; it never silently queues another copy. Cancelling the owning turn still interrupts delivery.

The foreground owner admits user steers in queue order. It releases the next input after tracked transport handoff or after the current delivery settles. Antigravity reports handoff when its local ACP writer takes ownership, so the next send can proceed while the first still awaits its native reply. An unsent steer releases the slot only after the owner has handled its disposition.

An explicit `NotConsumed` result proves that the addressed delivery did not consume input. The host may retain that input for a later owned admission after the previous invocation settles. That admission uses ordinary `turn_start`, a fresh invocation scope, and a fresh delivery attempt for the original journal entry. Native terminal coverage, native resource settlement, and host commit all precede the completed host result.

| State | Meaning |
| --- | --- |
| `Prepared` | No adapter has entered dispatch. A later prompt can include this input as earlier context. |
| `Sending` | The adapter committed its native correlation target before the write. A timeout or disconnect leaves this state uncertain. |
| `Accepted` | A native response or positively correlated history proves acceptance. The input is never replayed. |
| `Cancelled` | No adapter dispatched the input and its owner retired it, through a user cancel or through settlement of a failed or undispatched delivery. Automatic recovery skips it. A later preparation of the same identified input can return it to `Prepared`, so the input queue, not this state, records whether the user retracted it. The queue keeps a retracted user prompt as an unsent failed entry under a new input identity, because a preparation of the old identity returns that identity's record, which for a prompt retracted after acceptance is `Accepted` and would never be sent again. |
| `Discarded` | The user removed input whose delivery stayed uncertain. The provider may hold it, so the state is terminal: it never returns to `Prepared`, accepts no later evidence, and no longer blocks other dispatch. |

## Recovery checkpoints

The input owner checks a repeated user submission against the original authored prompt before applying queue controls. A matching prompt retains its delivery state and the call receives the current queue snapshot. New admissions publish the owner command's completion after the prompt transaction commits.

Preparing a receipt leaves the prompt queued in history while the owner opens its exchange. Before dispatching a root turn, Forge commits the turn request and binds the prepared receipt to the prompt's sending state in the same history transaction.

Stop can retire a prepared receipt for draft restoration before that history transaction commits. On reopen, the owner checks the latest receipt for the exact input and runtime. If the receipt records restoration, recovery retracts the provisional opening and restores a failed draft under a new input ID. A follow-up keeps its place, and an automatic prompt goes behind the queued follow-ups. The original prompt retains its recall history.

Across adapters, `provider.submission` and `provider.input_reconciliation` share the submission and attempt IDs. The latter records when a history lookup starts and whether the adapter reports acceptance, positive non-acceptance, inconclusive evidence, or an error. A receipt-read failure before the lookup has its own stage. An inconclusive result does not mean the provider rejected the input.

Each receipt retains a `SubmissionId` and a `DeliveryAttemptId`. Positive rejection can rotate the attempt on that receipt. A `Sending` record retains that exact attempt, an opaque conversation identity, and a versioned adapter checkpoint. Only the owning adapter interprets the checkpoint and checks native history for positive acceptance evidence. `input_reconcile` observes the original submission and attempt without sending input or opening a writable recovery binding. Unknown versions, lookup failures, and inconclusive evidence leave the outcome uncertain. Once reconciliation succeeds, the journal can restore the normalized conversation identity.

Explicit **Retry** of a user prompt checks the original receipt first. When history confirms acceptance, the owner settles the queue entry using that receipt. When delivery stays uncertain, Retry authorizes dispatch under the same logical input ID with a new receipt and attempt ID. The previous receipt stops blocking dispatch once the replacement exists and can still record a late acknowledgment. If the provider runs both sends, Forge keeps each observed native turn under its own identity. This authorization applies to the selected user prompt. Generated checks, child messages, task continuations, and commands retain their own delivery rules.

Tracking and local acceptance are explicit integration capabilities. Mock declares local acceptance at its own boundary; real adapters declare tracking before dispatch. Adding a provider does not require a journal allowlist change.

## Acceptance evidence

A successful local write is not evidence of acceptance. Each adapter relies on what its protocol documents:

| Adapter | Acceptance evidence | Lost-response recovery |
| --- | --- | --- |
| Codex | Successful native `turn/start` or `turn/steer` response | Exact client UUID in fully paginated native history. |
| Copilot | Native `session.send` message ID | One exact unclaimed primary user message after the saved history cursor. |
| Claude Code stream-json | `command_lifecycle` reports the input `uuid` as queued or later | Exact previously accepted receipt when available. |
| Antigravity ACP v1 | For a root prompt, the session's first root-turn activity after the prompt is published, or else a valid prompt completion. For a steer, its own valid prompt completion. | Preserve the uncertain delivery until the owner receives evidence or the user acts on it. |

Mock has no remote delivery boundary, and records local acceptance before processing.

### Codex

Codex commits `Sending` before `turn/start` or `turn/steer`, and supplies a correlation identity derived from both the journal entry and its delivery attempt as `clientUserMessageId`. Read-only reconciliation paginates `thread/items/list` for that exact attempt's `clientId`. A pre-admission JSON-RPC rejection (`-32600`, `-32601`, or `-32602`) returns the input to `Prepared`, and generic provider errors do not. Harness goal continuation is an ordinary separately journaled host input; adapters never invoke native goal continuation.

The [Codex App Server reference](https://developers.openai.com/codex/app-server#turns) defines these responses. `clientId` correlates a message but is not evidence that duplicate sends are deduplicated.

### Copilot

Copilot captures a native event-log cursor and the exact rendered prompt before `session.send`, and its returned message ID acknowledges acceptance. Reconciliation requires one exact match after that cursor, with a native message ID Forge has not already acknowledged. Multiple matches stay uncertain, and unsupported history, expired cursors, and transport errors do not establish absence.

SDK 1.0.26 documents that cancelling after its writer commits a frame can lose the response while the CLI still processes the message, and `MessageOptions` has no caller-supplied identity. See [Copilot's send implementation](https://github.com/github/copilot-sdk/blob/main/rust/src/session.rs).

### Claude Code

Claude Code runs as `claude -p` with stream-json input and output. Every user frame Forge writes carries a client-minted `uuid`, and the CLI answers each one with `command_lifecycle` frames (`queued`, `started`, `completed`) that echo it. `deliver_input` in `claude/provider.rs` commits `Sending` with a token naming the session, the input `uuid`, and the journal attempt before the write, and commits `Accepted` only after the CLI reports that `uuid` as queued or later; the write alone proves nothing. Reconciliation returns `Accepted` only for an exact previously accepted receipt and `Unknown` otherwise, because the CLI offers no read-only history query.

Steering writes another user frame into the running process. The CLI either folds it into the current model turn, completing its command before the turn's `result`, or leaves it queued at that `result` and starts a follow-up CLI turn for it. Either way, the CLI reports the steer `started` when it joins the next model request, which is the consumption report described above. `ClaudeSessionState` therefore ends a Forge turn at a `result` only when none of the turn's tracked commands is still queued or unseen. A steer that arrives after the turn end is decided fails with `PreparationFailed` and a rejected receipt, so Harness delivers it as a new prompt instead of losing it.

### ACP

Antigravity uses [ACP v1 prompt turns](https://agentclientprotocol.com/protocol/v1/prompt-turn). The `session/prompt` response ends the turn, so it is not an early acceptance receipt, and v1 has no mandatory client-assigned ID to prove delivery. Forge commits the session ID and method as `Sending` immediately before the transport call. Startup and attachment failures leave input `Prepared`. Bundled Antigravity steers by sending another prompt on the same session. The first reply can arrive before the second prompt finishes, so all admitted requests settle under the same Forge invocation. Each journaled steer requires its own valid response for acceptance.

A receipt that stayed `Sending` until the reply made every stop of a running turn an uncertain delivery: a Stop kills the agent, the reply never arrives, and Harness queued a `delivery unknown` copy of a prompt the agent had been answering for seconds, which the next prompt then ran a second time. A root prompt is therefore accepted at the first evidence that the agent took it. Forge publishes a root prompt only to an idle session, and a v1 agent reports a turn's output through `session/update` notifications before it answers the request, so the first root-turn activity after the publication belongs to that prompt. `AcpSessionState` implements `PromptObservation` (`acp/submission.rs`): `AcpConnection::request_prompt` marks the publication, `AcpSessionState::observe_native_start` records the first activity that follows it, and `AcpConnection::submit` then commits `Accepted` while the request is still running. The activity is the one that starts the turn: reasoning or answer text, a tool call or tool update, a plan, or a child the root spawned. Activity before the publication is not counted, and neither are notices, usage, mode, and configuration updates, which an agent can send unprompted. The reply still commits acceptance when no activity preceded it, and it retries an early commit that failed. A Stop that discarded the receipt first keeps its decision, because the journal refuses to accept a discarded entry.

A prompt the agent received but had not yet answered with any activity stays `Sending`. Killing the agent in that window leaves the delivery unknown, which is the truth: nothing on the wire shows whether the agent recorded the message. A steer also stays `Sending` until its own reply. It is a second `session/prompt` on a turn that already reports activity, and a `session/update` names no prompt, so output that follows a steer can still answer the original prompt.

The [ACP v2 draft](https://agentclientprotocol.com/protocol/v2/prompt-lifecycle) makes `session/prompt` return when the message enters the conversation. Forge negotiates v1, and must not apply v2 semantics to a v1 connection.

During steering, Antigravity can keep streaming prose from the original prompt after its RPC reply. Forge records terminal reply order at transport ingress and commits each request's receipt separately. If a steer needs a continuation, the continuation sends the typed input from its receipt, including any check results or attachments. Native message IDs mark prose boundaries when ACP sends them. Forge can also split an anonymous reply using exact native transcript evidence at settlement. During interruption, the recorded waiting input and separator can preserve a completed reply before a partial one.

## Acceptance and consumption

Acceptance proves that the provider owns an input, so the journal leaves that attempt settled. The provider can hold the steer until its current model call ends. Harness keeps accepted steering in the status area as `AwaitingConsumption` until the adapter reports consumption. The adapter publishes a native user item on the original invocation with `UserMessageStart::submission_id` set to the steering receipt. Harness uses that echo to place the steer in the transcript.

| Adapter | Consumption report |
| --- | --- |
| Codex | `userMessage` item whose `clientId` matches the `clientUserMessageId` sent on `turn/steer`. |
| Copilot | Root `user.message` with the accepted `messageId`, published by `EventDecoder::consumed_input`. |
| Claude Code stream-json | `command_lifecycle started` for the steering frame `uuid`, published by `ClaudeSessionState::command_lifecycle`. |
| Mock | One user item per journaled steer when the held response begins. |
| Antigravity ACP v1 | The adapter publishes a correlated user item when the steering request's own non-cancelled reply commits acceptance. |

Antigravity ACP v1 has no live user-message observation that identifies the steering attempt. The adapter uses the matching terminal reply as its echo and preserves the native stream's response boundaries, because Antigravity can still stream the original prompt's prose after that reply. A cancelled reply can settle the delivery receipt without publishing an echo.

A terminal result's covered inputs list accepted attempts, including when the turn ends with interruption or failure. Harness settles steering as `Unconfirmed` if the exchange ends without an echo or recovery detaches the invocation. Its transcript row keeps the user's text.

When Ctrl-I replaces a turn, the host includes user steers still awaiting an echo in one new submission and keeps each steer bound to its original transcript identity. The provider's confirmed start establishes consumption for the included steers. If the provider processed an earlier send without an echo Forge could match, it may see that steer again.

Before native steering dispatch, Forge records the receipt's attempt and host invocation and binds a queued user prompt to that invocation's exchange. A continuation that sends the steer as its prompt records the successor invocation in that receipt. The queue retains accepted steering until the exchange owner commits its transcript append. If the host stops first, recovery restores the text to the named exchange before removing the queue copy. Repeating recovery matches the same submission in history and leaves one row. When shutdown returns an unsent receipt to the queue, the receipt records that intent in the retirement transaction. A restart recognizes the intent even if the queue write did not commit.

In indexed history, an accepted steer appears with an unconfirmed marker when its turn settles without a consumption report. Late acceptance can add the same row after recovery, and later confirmation replaces its presentation at cutoffs that include the confirmation.

## Recovery before the next prompt

Before a later prompt dispatches, the runner reconciles older uncertain entries. It includes only definitely undelivered inputs as earlier context, keeping their order, skills, and attachments. Later queued inputs cannot be included in an earlier submission. Acceptance of a combined message commits all included inputs in one transaction, so a failed commit leaves them recoverable without authorizing duplicate execution. Each recovered input carries its original `CoveredInput { submission_id, attempt_id }`; the native `TurnResult` covers those exact attempts and the current input together. A new grouped prompt cannot rewrite an earlier input's journal identity.

Uncertainty blocks automatic dispatch and keeps the earlier input and newest prompt saved. Explicit Retry can replace the selected user prompt's unresolved receipt. A timeout after dispatch cannot enter the steering fallback queue. Accepted but unfinished work stays a failed or interrupted exchange.

## Generated deliveries and retracted prompts

Event history uses the workflow reservation or check batch identity to recover generated input in its recipient session. Before native dispatch, Forge links the prepared receipt and its exact attempt to the admitted delivery and invocation. Recovery reads that binding and the latest receipt separately from the immutable admission, so an accepted delivery survives loss of the queue acknowledgement. Reconnect builds a current queue from pending deliveries and omits old editor notifications.

When history includes the native source slot for an acknowledged check result sent as steering, replay uses the delivery binding to match the echo to the receipt and invocation. The echo positions the check result at its point of consumption, even if it arrived before the acknowledgement. At a history cutoff before the source slot, the acknowledged result remains unconfirmed.

A retracted copy keeps its original prompt identity as source metadata. The owner commits that attribution with the replacement queue entry. Composer recall lists the authored prompt once, and the replacement stays available for explicit retry.

## Retained attachments

The event history records attachment references in composer order when it commits the prompt. The artifact identifies the retained bytes by content hash. Each reference keeps its own filename and selection, so two attachments with identical bytes can appear under different names.

The attachment importer stores bytes under the history version that owns the prompt. Composer recall reads artifact metadata and the saved editor selection. Provider preparation opens the retained object, detects its media type on demand, and verifies its contents before passing a path or inline image to the adapter. The process caches the detected type by content hash. Missing retained bytes stop provider preparation while the authored draft remains available in recall.

## Add a provider

Persist the opaque correlation token before the first possible write, and acknowledge only a successful native response. Implement `Provider::input_reconcile` with read-only, fully paginated history. Return `SubmissionEvidence::Accepted` only for a positively identified input, `NotAccepted` only when positive evidence proves that exact attempt cannot later be consumed, and `Unknown` otherwise. Never turn a timeout, an empty history page, or a message substring into a rejection.

Render the turn with `PromptRequest::blocks` for the provider's channel and deliver it before the input in the same submission. With a developer-message channel, send `Blocks::lead` as one developer message, place `Blocks::user` at the start of the user message, and declare `ContextChannel::DeveloperMessage` in the provider's `ProviderIntegration::context_channel` so the open-time instructions describe it; otherwise place `PromptRequest::user_message_block` at the start of the user message. Send the user's own words from `TurnInput::user_input` unwrapped after the block, precede each recovered input with `RecoveredInput::block`, and render a steered input with `forge::input_block`. Never inspect other `TurnKind`s or write Harness text yourself; every element and instruction comes from `forge_provider_api::forge`. Return `InputAcceptance` only for a submission that carried its context, because Harness marks those sections delivered on acceptance and does not send them again ([Turn context](architecture/providers.md#turn-context)). Supply `SessionRequest::system_instructions` once, through the native system prompt or an open-time channel, and never repeat it on ordinary prompts unless the conversation may have lost it.

A provider that supports steering must also publish the consumption report described in [Acceptance and consumption](#acceptance-and-consumption) at the boundary its own trace establishes; without one, every steer ends as an unconfirmed row.

Test the write-before-acknowledge crash, acknowledgment commit failure, expired history, cancellation, attachments, and later queued input before enabling recovery.

## Verification and diagnostics

Verify the journal and generic lifecycle fixtures in `forge-harness` and native classifiers and wire fixtures in `forge-providers`. Start with the affected compiler checks, then select the exact regression names from the changed module. ACP simulated peers run in memory and need no provider credentials.

Run the Antigravity [submission fixture](../../lua/forge/tests/integration/views/harness/submission.test.lua) with the `lua-host-test` check inside Harness. Outside Harness, [build the development executable](building-and-testing.md#build) and run the selected cases from the repository root.

```nu
nu .forge/checks/lua-tests.nu nvim/lua/forge/tests/integration/views/harness/submission.test.lua
```

The fixture drives a simulated ACP peer in two cases. `submission` verifies that Forge sends the next input without replaying an accepted prompt. `unconfirmed delivery keeps the next input queued` verifies that losing the ACP reply preserves the unconfirmed-delivery error and blocks the next native send.

With tracing enabled, `provider.submission` log entries record delivery transitions, input IDs, attempt IDs, and owners. Native correlation tokens and receipt bytes remain private and are not logged.
