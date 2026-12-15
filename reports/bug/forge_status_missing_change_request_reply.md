# ForgeStatus does not show a change request reply on its Ask card

## Context

In `:ForgeStatus`, `A` opens or continues a discussion on a changed line. Pressing `C` on that card opens **Request Changes**. Forge captures the `/active` session when the composer opens. If none is selected, the request runs in the discussion's own session and Forge enables workspace writes there without changing approval mode. The composer shows the source location, not the receiving session.

## Reproduction

These steps describe the suspected cross-session case. The original report did not confirm which session received the request.

1. Open `:ForgeStatus` in a worktree with a changed line. Press `A` on the line, send a question with `Ctrl-S`, and wait for the reply.
2. Select a different Harness session in the same workspace with `/active`.
3. Return to the expanded Ask card. Press `C` on the card, enter a request, and send it with `Ctrl-S`.
4. Once the receiving session has answered, check the original Ask card for the reply under **Request Changes**.

## Observed behavior

The **Request Changes** composer opened and let the user send a message, but the reply did not appear on the original Ask card. The failure has not been independently reproduced. It is not known whether the receiving session recorded an answer or whether reopening ForgeStatus restores it.

## Expected behavior

The expanded Ask card shows the linked request as it queues and runs, then displays its answer under **Request Changes**, even if another session ran it. Pressing `Enter` on the request or answer opens the corresponding message in the receiving session's timeline. Unrelated turns from that session do not appear on the card.

## Investigation

The Ask card and the change request can span two sessions. The `thread` row identifies the Ask discussion by its `fork_session_id`. A request queued to another session has a `pending_messages` row with `id = "input-C"` and `recipient_session_id = "session-B"`. Its payload points back to the Ask discussion at `status_change.message.turn.kind.context.source.discussion_session_id`.

When Harness admits the request, it writes the receiving `exchange` row and removes the pending row in the same transaction. The exchange has `session_id = "session-B"` and `opening_input_id = "input-C"`. For an Ask discussion backed by `fork-A`, the relevant excerpt of `exchange.opening_generated_input_json` is:

```json
{
  "kind": "status_change",
  "context": {
    "source": {
      "discussion_session_id": "fork-A"
    }
  }
}
```

The source also carries the worktree, base commit, path, and anchor fingerprint. ForgeStatus lists both queued and admitted requests for that worktree and base. It attaches a request to the Ask card by discussion ID and checks the saved path and fingerprint. Once the link has an exchange ID, the expanded card can read just that input's exchange from the receiving session. The answer stays in that exchange. The existing records already express the relationship, so displaying the reply does not require a schema change or a second copy of the answer.

To narrow the failure, check whether the receiving timeline has the answer and whether the inline request is missing entirely or remains **Queued**. If the answer appears on the original card after reopening ForgeStatus in the same worktree and expanding the card, investigate the live refresh from queue to exchange. If it remains missing despite a saved answer, check the saved link lookup, card attachment, and exchange read. The root cause is not confirmed.
