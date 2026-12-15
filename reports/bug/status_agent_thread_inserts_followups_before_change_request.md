# Forge Status inserts later agent replies before an earlier change request

## Context

The reporter used the agent thread view in Forge Status on macOS, with session history enabled and the Copilot provider. The Harness state directory was labeled `v116`. That is a state-format label, not a verified Forge release version. A and C below denote the reporter’s agent interaction and change-request interaction, respectively.

## Reproduction

Reporter’s sequence, not independently reproduced:

1. In Forge Status, start an agent interaction (A) and wait for its reply.
2. Submit a change request (C) in the same thread.
3. Return to A and obtain another reply. Inspect its position relative to C in the agent thread view.
4. To check the rendering symptom separately, use a reply containing Markdown headings and a fenced code block with a source-range link. The affected reply contained these elements, but they are not known to be required to trigger the issue.

## Observed behavior

The reporter saw the new A reply **above** the already-submitted C request, rather than at the end of the thread. The reporter also said the latest reply rendered incorrectly in this view. The specific visual discrepancy was not captured, and it is not established that the two symptoms share a cause.

Session history contains the assistant’s final Markdown. The smallest relevant diagnostic excerpt for that reply, in chronological order, is:

```text
T+0 ms   adapter.observation  incoming  item.completed.agent_message
T+35 ms  adapter.observation  incoming  turn.completed
T+37 ms  ipc.notification     outgoing  exchange_updated
```

These events establish that Harness received the completed reply and emitted an update. They do not establish where the editor inserted it, how it rendered, or whether the underlying history was reordered. No error code appears in this excerpt. Root cause is unknown.

## Expected behavior

The visible thread preserves the interaction order: first A reply → C change request → later A reply. Returning to A should not place new replies above intervening requests. The final reply’s headings, code fences, and source links should render in the agent thread view with the same structure as the stored Markdown.