# Provider retries

Retrying a failed model request can repeat completed tool work, so an error message that sounds temporary is not evidence that a retry is safe. Forge retries only a confirmed terminal network or capacity failure whose attempt produced no tools, model text, plan mutation, or control result. Transport loss without a terminal provider response stays a failure.

This guide explains the retry contract and how to allow a new error. For the delivery of user input, see [Provider submissions](provider-submissions.md).

## Lifecycle

`provider/retry.rs` owns retry policy shared by root, child, and Background sessions. Each attempt waits on the shared session execution engine, which separates submission acceptance from normalized terminal evidence. A successful submission RPC cannot trigger completion or a retry. The retained failed turn carries an explicit `RetryDecision`, separate from its normalized error. `RetryableFailure::new` accepts only a failed `TurnResult` whose decision is `Allowed`; normal completion, interruption, and `NotAllowed` cannot construct retry authorization. The host additionally checks `replay_safe` against completed host effects before scheduling continuation. After native settlement and the host commit barrier, the host journals a new continuation instruction under `JournalOrigin::HostContinuation` and submits it with ordinary `turn_start`. It uses a fresh invocation scope and submission identity in the same owner and exchange, preserves completed work and effects, and does not resend the accepted original input. Provider adapters supply normalized failure evidence and never decide continuation policy.

When the provider proves that input was unconsumed, the live owner can rotate its send attempt and admit a fresh invocation. A timeout, disconnect, or rejection after possible dispatch surfaces as a concrete failure. Resending a failed user draft requires an explicit action, and a live Retry keeps its original authored prompt ID.

The first attempt has no delay. Five retries then wait 1, 5, 30, 60, and 300 seconds. The budget belongs to one runner invocation and does not reset after each error. After the fifth retry, or on any non-retryable error, the actual provider error goes through the normal failure path.

The host publishes `RetryEvent::{Scheduled, Cleared}` for retry presentation, and `SessionPhase::RetryingProvider` shows it, for example `Working · retry 2/5 · retrying in 5s`. Cancellation drops the runner's wait, so no background timer can send a later retry.

Indexed history records each schedule change under the original attempt. The schedule and observed elapsed time commit together before the host publishes status. A running exchange reads the latest change through its history cutoff. Starting another attempt still requires the retained runner's authorization.

## Allowlist

Provider metadata was checked against the sources below on 2026-10-20.

| Provider | Accepted metadata | Additional condition |
| --- | --- | --- |
| Codex | `codexErrorInfo: "serverOverloaded"` | The native turn finishes with `status: "failed"`. |
| Codex | `httpConnectionFailed`, `responseStreamConnectionFailed`, or `responseStreamDisconnected` | `httpStatusCode` is null, 408, 500, 502, 503, or 504, and the native turn finishes as failed. |
| Copilot | `errorType: "query"` with `statusCode` 408, 500, 502, 503, or 504 | The root session becomes idle within 30 seconds, and the attempt stays replay-safe. |

All other errors fail without a Forge retry, including authentication, authorization, quota, policy, context limits, generic internal errors, HTTP 429, unknown codes, and tool errors. A generic internal error alone does not prove a temporary problem.

Copilot SDK 1.0.26 classifies `errorType: "model_call"` as a native transient error and its agent loop continues, so Forge keeps reading and does not start an overlapping retry. Codex nonterminal error notifications likewise start no retry. Codex retries a timed-out or disconnected model request itself, up to five times within the same turn, and announces each retry with an `error` notification whose `willRetry` is true; the protocol states that such an error does not interrupt the turn. The Codex decoder therefore attributes no error to the turn or thread for it and only traces `provider.native_retry`, because a recorded error would draw a `Provider turn error` row under a turn that went on to complete. An `error` notification without `willRetry`, including the one Codex sends after its last retry, still becomes the turn's error.

Sources:

- [Codex error variants](https://github.com/openai/codex/blob/main/codex-rs/app-server-protocol/src/protocol/v2/shared.rs), file blob `65c7db5aebe8bb5e3d5653a9109d412f099e1edb`.
- [Codex `ErrorNotification`](https://github.com/openai/codex/blob/main/codex-rs/app-server-protocol/src/protocol/v2/notification.rs) and its `will_retry` field, checked on 2026-11-20.
- [Codex turn input](https://github.com/openai/codex/blob/main/codex-rs/app-server-protocol/src/protocol/v2/turn.rs), file blob `38b00228a6d4c0693c13daa03734bb8f121007dc`.
- [Copilot session error schema](https://github.com/github/copilot-sdk/blob/main/nodejs/src/generated/session-events.ts), file blob `dc403c7b0f8fbeb7ff6c755e72810ef447727ecd`.
- The installed `github-copilot-sdk` 1.0.26 `SessionEvent::is_transient_error` implementation.

## Allow a newly observed error

1. Capture the final error and the provider lifecycle before it from the session log, including the provider version, exact code, HTTP status, turn identity, and whether the provider continues on its own.
2. Verify the metadata against the provider's schema or implementation. Establish whether the failure is temporary, whether native execution has ended, and whether any tool or model output can already have occurred. A message substring, a generic `recoverable` flag, or a broad HTTP range is not proof.
3. Add the smallest exact match inside the corresponding private module in `forge-providers`, and keep unknown codes rejected. If safe termination or replay cannot be established, leave the error out and design reconciliation separately. The shared API and Harness must never inspect native codes or messages.
4. Add a positive classifier case and neighboring negative cases. Exercise the adapter's terminal event, recovery, exhausted budget, cancellation, and output-before-failure paths. Leave the shared schedule and status logic unchanged.
5. Update the allowlist with its evidence and provider version, run the targeted tests, rebuild, and verify the status in a fresh host.

## Diagnostics

The live exchange owner keeps the retry schedule and its elapsed clock in memory. The status displays the current attempt and deadline from that resident state. A replacement owner settles the interrupted exchange from its saved turn outcomes and opens a new exchange for the next request.

With Harness tracing enabled, `/log` keeps `provider.retry` entries for failed, scheduled, started, recovered, stopped, exhausted, and cancelled retries. Failed entries retain normalized categories and correlation identities; native codes, payloads, error text, and opaque recovery bytes do not cross this boundary. Provider-specific reproduction data belongs in a private adapter fixture.

When retries run out or completed effects prevent continuation, Harness shows the last failed attempt's own message. If that attempt has no nonblank explanation, Harness falls back to its typed failure. A later success clears the retry status and carries no earlier error into the answer.

Test exhaustion with distinct messages on successive attempts and again with a blank final message. Check that the schedule and submission identities follow the same rules in both cases, that only the final attempt supplies the terminal explanation, and that retry traces omit the messages.
