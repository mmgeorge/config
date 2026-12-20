# Provider input delivery

A prompt can enter the session queue, reach the provider and appear in a model request at different times. [Harness](architecture/harness.md) records those boundaries separately so a lost reply cannot trigger duplicate delivery.

## Queue admission

The session owner commits the request before native dispatch. A repeated operation ID with the same intent returns the committed outcome. The driver rechecks the queue entry's ID and revision when claiming it because the user may have edited it since the status preview.

## Handoff and Stop

Native handoff and Stop share an admission boundary. Before handoff, Stop can retract a provisional opening and restore its draft. After handoff, Stop retains the exchange and interrupts that invocation. A timeout or disconnect leaves delivery uncertain. Only positive evidence that the provider cannot consume an input permits automatic requeue.

## Acceptance and consumption

Acceptance confirms native admission. Consumption places a steering message in the conversation. An observation can arrive before the acknowledgement, so the owner correlates both to the original invocation and input.

- Codex acknowledges a start or steer request and echoes the attempt's client ID on the native user message.
- Copilot returns a message ID from `session.send`. The matching root `user.message` establishes consumption.
- Claude Code identifies the queued frame by UUID. Its `started` event places the input at the next model request.
- Antigravity uses the request and reply boundaries described below.

### ACP

Antigravity answers `session/prompt` at completion. Correlated root activity can establish earlier acceptance. A steer uses a second prompt on the same session. When the preceding request hands off to the new one, its reply confirms acceptance. The next model response establishes consumption. If there is no subsequent output, the steer's own reply places it.

## Recovery and replacement

Check results and child reports stay pending until the receiving invocation accepts them. A replacement owner recovers pending work by recipient and exchange. Resending a stopped user prompt requires explicit user action. A [provider retry](provider-retries.md) supplies a continuation under a fresh identity.

## Attachments

The editor keeps ordered source paths separate from authored text. Harness resolves leading skill selectors before assembling [turn context](architecture/providers.md#turn-context). At handoff, Forge reads attached files and prepares the content each adapter supports. An unavailable source fails preparation before native submission.
