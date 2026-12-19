# Harness timeline and presentation

The timeline shows a session while it runs and after it reopens. Harness owns exchange order, activity and recorded outcomes. Rust turns those facts into a transcript and a status document. Neovim owns the windows, selection and unsent draft.

## Timeline stream

Each session has one presentation. Harness selects the entries to show, `forge-transcript` renders their content and `forge-session-view` maintains the document and its block index. Windows can share that document while keeping their own widths and input sequences.

Streaming text updates the active fragment under a stable identity. A change in role or visibility can replace the containing entry. A client that falls behind the retained sequence of patches receives a snapshot. [Buffers and rendering](buffers-and-rendering.md) describes how the editor publishes either result.

### Saved timeline hydration

Admission reserves one summary per exchange in the same transaction. Settlement fills the summary and moves the selected final response to that row under its original body address. The exchange owns ordering, opening text and closure. A detached exchange without a committed result shows its opening and an interruption label, or a cancellation label if it recorded Stop.

The root history reader captures three queries in one SQLite snapshot. It reads exchanges with their summaries and text previews, notice headers for the visible exchanges and session, and standalone compactions. Forked histories resolve their pinned ancestry first. The renderer formats the captured rows after that snapshot ends.

The first page uses the transcript window height. The reader merges the three streams by time, entry kind and identity, keeping attached headings with their exchange. Scrolling toward the beginning or asking for the previous prompt beyond the first loaded block requests an older page. The host prepends that page through the same document revision sequence as live updates. The editor can then locate the original block and continue navigation without replacing the user's current selection.

An exchange summary carries the totals for its Questions and Agents folds. Opening a fold loads its direct records. Nested sections and long outputs load independently. A question answered in a later exchange updates the original Questions count and the later opening. A failed exchange can still have a workspace comparison because the failure and checkpoints describe separate outcomes.

An open source can supply a warm fork with a committed, collapsed prefix at the same width and heading preferences. The fork shares immutable text pages and gets its own navigation, folds and body paging. A missing prefix, expanded detail or changed render profile selects the indexed history reader.

## Exchange content

An exchange groups an opening request, steering messages, reasoning, tools, child activity and the final response. Each event retains its owner even when a later exchange has started. Child results appear under their parent. Opening a child transcript changes which entries the view projects while preserving the parent session.

[Native child observations](child-agents.md#execution-and-observation) use a binding-scoped identity. The broker filters full private reasoning before display and retains the last committed child state when a mismatched event arrives. A missing turn link or lost provider connection can leave partial detail. Neither condition implies success.

The [history writer](../../../rust/forge/crates/forge-harness/src/storage/history_observed.rs) commits native children under the delegating exchange and their observed turns and items under the child's ID. The parent summary retains compact child measurements for the Agents heading. The Agents fold opens captured child activity after the provider exits. Previously active children appear incomplete if the provider stopped reporting before a result.

The transcript keeps interim replies in the Thought fold and places the confirmed final reply outside it. Interrupted assistant messages remain in history but do not appear as completed answers. A suggestion preview uses the captured source and edit coordinates, so a later worktree change cannot silently change the proposal.

## Node state and paging

The presentation tracks expansion by node identity. Reflow can change screen rows without losing the selected exchange. A page request addresses an existing node and revision. Obsolete replies cannot attach output to a replacement node. Closing a fold removes its visible descendants while keeping their expansion choices.

## Check results

[Project checks](project-checks.md) can keep an exchange open after a provider reply. Until the provider receives outstanding results, that reply remains commentary. The saved reader uses the same delivery dependencies to reconstruct the final response boundary. The Checks section groups outcomes and exposes diagnostics and output on demand. Internal delivery messages stay out of the transcript.

## Status

Harness derives the visible phase and concurrent activity from session state. The editor uses the published metadata for animation, hints and response reveal. Cancellation updates the status and transcript from the same decision. Acknowledging Stop ends the visible work even while provider cleanup continues.

Between turns the owner checks whether a task continuation, queued input or compaction can actually proceed. For an eligible handoff it keeps the status pane open with `Working` and no elapsed clock until the successor starts. A blocked queue alone cannot keep the pane open. Changes to admission or cancellation cause the owner to reconsider the handoff.

## Usage and durations

The exchange clock measures active work. It pauses during required input and permission waits and stops before finalization. Overlapping tool intervals count once toward total tool time. Provider throughput requires native call timing. Missing timing leaves the rate unavailable.

The host supplies the next elapsed-label deadline. Lua schedules a refresh even when the provider sends no events. Spinner frames update decorations independently, so animation does not change the transcript text.

## Transcript window and pickers

The editor follows new output while the reader stays at the tail and preserves the reading position when the reader moves away. Session selection and the session handling a callback can differ. A background reply therefore cannot decide which composer receives the next submission.

When switching sessions in place, Neovim prepares the target transcript in a hidden window. The current panes and picker stay visible until the target can replace them together. A superseded switch discards its hidden window. Leaving a session retains its buffers and draft for reuse. Deleting it releases its presentation, subscriptions and buffers.
