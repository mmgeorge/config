# Harness timeline and presentation

The timeline shows a session while it runs and after it reopens. Harness owns exchange order, activity and recorded outcomes. Rust turns those facts into a transcript and a status document. Neovim owns the windows, selection and unsent draft.

## Timeline stream

Each session has one presentation. Harness selects entries, reads the relevant saved ranges and binds actions to the session. `forge-timeline` maintains the block index, revisions, expansion and Markdown fragments. It uses `forge-transcript` to render rows from prepared records and loaded text. Windows can share that document while keeping their own widths and input sequences.

Streaming text updates the active fragment under a stable identity. Root exchange updates project in O(1) without reprojecting the entire exchange. Starting a new turn updates the exchange incrementally, `refresh_tool_lifecycle` updates a completed tool's heading, tool-group heading, and exchange summary blocks in place, and `begin_visible_tool_group` opens the first visible tool group in place even on multi-turn exchanges. A change in role or visibility can still replace the containing entry. A client that falls behind the retained sequence of patches receives a snapshot. [Buffers and rendering](buffers-and-rendering.md) describes how the editor publishes either result.

Expanding a section, loading another page and changing diff controls advance the same transcript revision as incoming output. Neovim serializes those requests with synchronization. After a successful view change, it preserves the reader's position through the next publication, even when that publication also carries live output. Later updates follow the tail again in windows that still show it.

Each `TimelineEntry::Exchange` stores compact child headers in `agent_summaries: Vec<ChildSummary>`. The parent uses those headers for the `Agents` fold and spawn activity. Child transcripts load in their own views.

The presentation applies render operations before passing document identity, revisions and status to session publication. Within a 64 ms window, publication combines document wakes and retains the newest status-bearing revision. It encodes the combined `document_changed` event when it flushes the window. [Timeline updates](../../rust/crates/forge-harness/src/session/updates/stream.rs) · [Session publication](../../rust/crates/forge-harness/src/session/publication.rs)

### Loading a saved timeline

Admission reserves one summary per exchange in the same transaction. Settlement fills the summary and moves the selected final response to that row under its original body address. The exchange owns ordering, opening text and closure. A detached exchange without a committed result shows its opening and an interruption label, or a cancellation label if it recorded Stop.

The root history reader captures three queries in one SQLite snapshot. It reads exchanges with their summaries and text previews, notice headers for the visible exchanges and session, and standalone compactions. Forked histories resolve their pinned ancestry first. The renderer formats the captured rows after that snapshot ends.

The first page uses the transcript window height. The reader merges the three streams by time, entry kind and identity, keeping attached headings with their exchange. Scrolling toward the beginning or asking for the previous prompt beyond the first loaded block requests an older page. The host prepends that page through the same document revision sequence as live updates. The editor can then locate the original block and continue navigation without replacing the user's current selection.

An exchange summary carries the totals for its Questions and Agents folds. Opening a fold loads its direct records. Nested sections and long outputs load independently. A question answered in a later exchange updates the original Questions count and the later opening. A failed exchange can still have a workspace comparison because the failure and checkpoints describe separate outcomes.

An open source can supply a warm fork with a committed, collapsed prefix at the same width and heading preferences. The fork shares immutable text pages and gets its own navigation, folds and body paging. A missing prefix, expanded detail or changed render profile selects the indexed history reader.

The timeline marks the boundary between inherited history and a fork's own entries with a standalone divider. Enter anywhere on the divider opens the source session. The divider stays on one row by shortening long source names and dropping the age when space is tight.

The session relationship supplies the source ID and the fork's creation time. When opening or previewing saved history, the host reads the source name from the session row that the lineage query already joins in the page's snapshot. A warm fork uses the source metadata available during preparation. Both paths derive the notice from session records, so older forks display it too.

## Exchange content

An exchange groups an opening request, steering messages, reasoning, tools, child summaries and the final response. Each event retains its owner even when a later exchange has started. Child timelines stay out of the parent `Thought` fold and render on demand when the reader opens a `SelectAgent` view, preserving the parent session.

Native child observations use a binding-scoped identity. The session filters full private reasoning before display and retains the last committed child state when a mismatched event arrives. A missing turn link or lost provider connection can leave the detail and outcome incomplete. [Child observation](child-agents.md#execution-and-observation)

At exchange settlement, the [settlement writer](../../rust/crates/forge-harness/src/history/event_store/settlement.rs) commits native children under the delegating exchange and their observed turns and items under each child's ID in one transaction. Expanding a saved `Agents` or `Thought` fold reads the stored child summaries through [history_observed.rs](../../rust/crates/forge-harness/src/history/history_observed.rs). Thought uses the summaries' start times to place spawn rows alongside other activity. Previously active children appear incomplete if the provider stopped reporting before a result.

Spawn rows link to the corresponding child transcript. Codex child interactions appear as notices under the owning turn's commentary, with a folded message body when available. Consecutive spawns or consecutive interactions of the same kind share a collapsed group. Harness records interaction notices and their bodies at exchange settlement, and the final response selector considers assistant replies separately.

The transcript keeps interim replies in the Thought fold and places the confirmed final reply outside it. Interrupted assistant messages remain in history but do not appear as completed answers. A suggestion preview uses the captured source and edit coordinates, so a later worktree change cannot silently change the proposal.

### Linked source excerpts

Harness verifies a linked quote against the workspace file before adding context.
The session view keeps the verified source and expansion state with the message.
It projects line numbers into the gutter so copying code omits the numbers.
Excerpts share gap controls and highlighting with diffs. Expanding a gap reveals
lines from the same source snapshot and preserves the authored message.

The transcript and review renderers share one fold constructor for a single block. Each caller chooses the preview boundary and whether the fold starts closed. The editor applies the resulting range and preserves the reader's selection during deferred updates.

## Node state and paging

The presentation tracks expansion by node identity. Reflow can change screen rows without losing the selected exchange. A page request addresses an existing node and revision. Obsolete replies cannot attach output to a replacement node. Closing a fold removes its visible descendants while keeping their expansion choices.

## Check results

[Project checks](project-checks.md) can keep an exchange open after a provider reply. Until the provider receives outstanding results, that reply remains commentary. The saved reader uses the same delivery dependencies to reconstruct the final response boundary. The Checks section groups outcomes and exposes diagnostics and output on demand. Internal delivery messages stay out of the transcript.

## Status

`TimelineStream` owns live session status separately from ordered transcript entries as `StatusState` (`phase`, `status_thoughts`, `agents`, and `checks`). `TimelineEntry::Status` is not stored in `entry_list`, so status-only updates emit `TimelinePatch::status` without mutating transcript entries or advancing the transcript `BufferDocument` revision. When an active plan implementation carries comparison evidence, `SessionPresentation` projects its `Declaration comparison` fold directly from `StatusState::active_comparison` outside chronological exchange ordering.

Harness derives the visible phase and concurrent activity from session state. The editor uses the published metadata for animation, hints and response reveal. For active plan execution, `SessionPhase::Working` carries a slim `ExecutionStatus` with the execution ID, comparison revision, and compact counts (`has_comparison` and `attention_file_count`). The full `Option<Arc<SemanticProgress>>` is shared in memory for local transcript projection and omitted from wire serialization (`#[serde(skip)]`), keeping `document_changed` notifications small. Cancellation updates the status and transcript from the same decision. Acknowledging Stop ends the visible work even while provider cleanup continues.

The status document supplies the review key hint. The artifact shortcut reads the pending plan ID from the session phase or the active plan after a paused restart. It can open review before the status window renders. Activating a transcript row instead opens the revision recorded on that row.

When the reviewer saves a change request, PlanReview captures the visible discussion through the selected reply. The planner receives its usual source and conversation context. The timeline uses the separate message text, roles and review addresses to group each comment with its own discussion. Opening a saved revision fold reads that snapshot from the notice's review artifact. It never needs to replay the discussion session. Older comments without a snapshot retain their original feedback text.

The live [child agent](child-agents.md#execution-and-observation) status uses task names, reported execution settings, and optional reasoning previews from the in-memory child exchanges. The status renderer uses the delegation tree and shared settings to group agents, then chooses a layout for the available width. The editor animates the clocks and spinners in that layout.

Between turns the owner checks whether a task continuation, queued input or compaction can actually proceed. For an eligible handoff it keeps the status pane open with `Working` and no elapsed clock until the successor starts. A blocked queue alone cannot keep the pane open. Changes to admission or cancellation cause the owner to reconsider the handoff.

A provider can supply a reason for a pause in the active turn. Neovim displays it alongside the working indicator until the provider clears it, message or tool activity resumes, or the turn completes. Pause text is live presentation state and stays out of saved history.

## Usage and durations

The exchange clock measures active work. It pauses during required input and permission waits and stops before finalization. Overlapping tool intervals count once toward total tool time. Provider throughput requires native call timing. Missing timing leaves the rate unavailable.

For running headings, tools, tool groups, checks, and child agent rows, Rust attaches `LiveClock` metadata instead of rewriting text each second. Lua renders and ticks those elapsed labels locally on the render loop, and Rust replaces the clock with static final durations when work settles. Spinner frames likewise update decorations independently, so animation does not change the transcript text.

## Transcript window and pickers

Before committing the first patch or snapshot in an update, the editor checks which transcript windows show the bottom of the timeline. Only those windows follow live output or reveal a completed response. Checking before the text changes lets the editor distinguish new rows from a reader scrolling up, even when the prompt has focus. Session selection and the session handling a callback can differ. A background reply therefore cannot decide which composer receives the next submission.

When switching sessions in place, Neovim prepares the target transcript in a hidden window. The current panes and picker stay visible until the target can replace them together. A superseded switch discards its hidden window. Leaving a session retains its buffers and draft for reuse. Deleting it releases its presentation, subscriptions and buffers.
