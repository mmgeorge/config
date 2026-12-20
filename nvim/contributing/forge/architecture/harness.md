# Harness sessions and tasks

Harness coordinates conversations, provider execution and durable work in the Rust host. Neovim sends user actions and displays the host's published state. Keeping lifecycle decisions in one place lets a conversation survive the loss of its editor view without replaying a submitted operation.

## Process and session ownership

A **session** is a saved conversation with its own settings, input queue and history. A live owner holds the session lease and coordinates provider work. The host can serve multiple sessions in one Neovim process. Each session has separate execution and control paths so a user can steer or stop work while a provider turn is running.

The owner publishes snapshots and changes to the editor. A replacement owner starts a new publication epoch. The editor uses that identity to discard late updates and refresh the [timeline](timeline.md) from the current owner.

An interactive open reserves the document and view identities in Neovim. The host starts the provider and prepares the transcript concurrently. The reply includes the document, input queue and publication position, so the editor can attach without fetching them again. Readiness can arrive in that reply or in a later event. Neovim checks both the opening request and the owner epoch before applying it.

For a new interactive conversation the broker keeps the reserved session in memory until the exchange owner accepts the provider binding. The owner inserts the conversation with its native identity before releasing queued input. A failed launch leaves the draft with the live owner and creates no empty conversation in the catalog.

A fork reserves a separate owner for the child. Ordinary forks and asides ask the provider to copy its latest available conversation state when the source binding supports live forks. The source owner can keep running during that copy. A provider that supports only checkpoint forks needs a completed checkpoint. Historical forks always use the selected checkpoint.

Attached editors can queue input during the copy. Other callers wait for the owner to accept the copied binding and commit the child. A failed copy or binding open leaves no saved child.

Worktree, Repo and All filter the session catalog. A preview never changes ownership. An explicit resume acquires the session lease before changing the saved workspace. Implicit lookups, including messages from another session, cannot move a conversation. An unfinished file restore must be recovered in its original checkout first.

The new owner uses the destination's settings, check definitions and language services. It keeps the conversation and native provider identity. The first foreground turn tells the provider that the workspace changed. A move outside the recorded repository detaches the active task so that earlier instructions cannot authorize work in an unrelated project.

The worktree command releases the original session before asking the isolated
Utility provider for a branch name. Status owns checkout creation and setup.
Only the final launch differs from an interactive open. WezTerm skips the
workspace switch, and the new editor claims a private one-use prompt file
instead of starting a fresh chat. It verifies the checkout and session before
submitting through the composer. The source waits for the input response,
not just the pane ID, and never retries an unconfirmed submission automatically.

Issue actions use the same one-use file but start a new conversation in
the foreground. On UI attachment, Neovim records its process ID and
existing RPC socket under its local WezTerm pane ID. For a running editor,
Forge activates the pane and sends only the receipt path and destination
identity over RPC. The receiver checks the pane, process and checkout
before opening a new tab. Both new and running editors check the session
workspace before submitting the prompt and acknowledge input admission
through the receipt. A missing registration stops delivery rather than
starting a competing editor.

### Aside sessions

An aside has its own conversation and access policy. It can inspect permitted history and send a message to its origin through the origin's normal input queue. Reading the origin's history grants no execution authority there.

## Input delivery

An **exchange** groups the initial request with the provider turns, tool activity and follow-up work it causes. A **turn** is one provider invocation. A **task** can span several exchanges and retains its workflow phase independently of the current turn.

Queued input waits for an exchange boundary. Steering targets the current exchange and can reach a running turn or start a continuation. Harness separates live queue acceptance from committed provider acceptance. Unsent work and Status and discussion reservations live on the session owner. A view can detach and reconnect without replacing that owner. Closing Neovim retires the owner’s inbox and drops queued work. Authored prompts remain available for recall, and accepted exchanges and their receipts remain in history. Late results publish only to their original owner while that exchange remains open. Pruning requires an idle state lease, so it cannot collect artifacts while a live queue can still use them.

[Provider adapters](providers.md) declare how configuration changes affect a binding. Local settings can take effect immediately. Other changes need an idle binding or a restart. The owner coordinates that transition with ongoing work so a replacement cannot take over an unfinished invocation.

## Exchanges and cancellation

The exchange owner collects provider completion, admitted callbacks and [project checks](project-checks.md). Checks can run alongside native agents in either launch order. The provider delivers [native child](child-agents.md) results inside its own conversation. Harness attaches observed activity to the originating exchange without injecting a second answer. An exchange can remain open after the provider turn ends while checks finish and their results reach the parent.

During a running exchange, the foreground loop operates as a batched in-memory observer. On each wake, `apply_foreground_session_observations` drains `pending_session_observations` in one pass, mutating active root and observed child state in memory and stopping early only at interactive boundaries such as root turn completion, approval requests, question changes, or exchange settlement. Streaming observations coalesce into a single presentation wake without per-event `observation_publication_in_flight` gating, reserving that serialization only when an observation emits broker-level session events.

Stop separates the user's decision from provider cleanup. The host acknowledges cancellation, clears the working status, and settles the exchange immediately without draining steering echoes or waiting on a collection deadline. Once an exchange settles, Harness drops late native item events for that invocation and logs a debug trace entry instead of patching settled SQLite rows. A new request can appear as working while execution waits for the previous invocation to release its resources. The provider owns interruption of its commands. If interruption fails or exceeds its deadline, Harness isolates the failed binding and attempts recovery before admitting further work.

## Tool execution deadlines

Provider activity can omit an item's completion even when a later retry succeeds. Harness keeps the two observations separate. An incomplete observation cannot interrupt a turn, fail an exchange or pause a goal. The provider owns its execution limits. The [check supervisor](project-checks.md) captures the configured execution deadline when a check starts. Pending [approval](permissions.md) requests retain their own deadline.

When write access changes, Harness closes admission to new callbacks and drains accepted work before replacing the active scope. This barrier uses the original invocation and item identity. A successful retry cannot release another item's access. Historical timeout records remain readable in the timeline.

## Tasks and recovery

A task can be active, suspended or finished. Planning separates an editable draft from a submitted review. Implementation tracks execution and verification against an accepted plan. A goal retains its objective while work continues. Suspension preserves the phase, and the host derives the next action from committed task state.

A provider's completion request remains provisional until the turn settles and the host verifies the relevant task conditions. [Planning](planning.md) describes revision ownership and acceptance. A question or review can pause progress without relinquishing the task.

## Durable storage

Versioned SQLite storage records sessions, exchanges, turns and their outcomes in WAL mode with `PRAGMA synchronous = NORMAL`. Persistence follows an observer model with writes only at exchange boundaries:

- **Exchange open:** Admission commits the `exchange` row, its partner `exchange_summary` row, and the initial Git checkpoint in one transaction.
- **Live execution:** Streaming deltas, tool updates, and observed child activity mutate in-memory state only, performing zero mid-exchange SQLite reads or writes.
- **Exchange settlement:** When an exchange reaches a terminal state, `storage/event_store/settlement.rs::write_settled_exchange_contents` flushes all root and observed child turns, messages, tools, summaries, and the final checkpoint in one batched transaction.

Saved views read summaries first and load addressed details on demand. Total crash recovery of mid-exchange history is not a goal. The native provider harness owns conversation execution and recovery, and Git checkpoints serve as the workspace source of truth. If the host crashes before settlement, partial tool output and in-flight responses are lost, and reopening the session marks any unfinished exchange without a live owner as `Interrupted` while retaining its opening prompt and initial Git checkpoint. Reopen distinguishes an acknowledged cancellation from an interrupted owner, skips replaying incomplete tool calls, and lets the user continue the session with the next prompt.

A session records its last workspace and, for Git, the identity of the common Git directory. Each exchange records its workspace and repository at admission so later session opens do not change its origin. Older exchange rows keep their origin unset when the history schema did not record it.

## Context and compaction

Compaction changes the context available to a provider while retaining Forge's saved conversation. Harness tracks provider measurements separately from its transcript so an old context estimate cannot stand in for a measurement after compaction.

## Rollback

Rollback selects the last exchange to retain. Harness coordinates the saved history boundary with the provider's conversation checkpoint. Restoring workspace files is a separate choice that requires a [workspace checkpoint](checkpoints.md). Keeping the conversation and file boundaries distinct allows an undo that preserves local edits.

## Embedded resources

The embedded Harness resolves checks, skills and permission rules from caller-supplied data. It shares parsing and policy evaluation with the live host. The live host additionally owns filesystem discovery, session leases, history and provider processes.
