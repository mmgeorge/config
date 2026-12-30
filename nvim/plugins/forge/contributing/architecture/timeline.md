# Session timeline and transcript

The timeline orders a session's exchanges, notices and checks. The session keeps the active exchange available while the editor is detached or between turns. A shared timeline owns synchronous access to those records and to the open `Transcript` that renders the transcript and status documents. Neovim owns the windows, selection and unsent draft. [Timeline owner](../../rust/crates/forge-harness/src/session/timeline.rs)

## Live updates

The session checks the invocation before applying a provider event to its exchange. Root and child event handlers share the content update path. It updates the exchange and attached transcript under the same timeline lock. While a turn runs, `ActiveExchange` and the timeline share one record through an `Arc`. The session releases its reference under the timeline lock, edits the record in place when no reader holds it, and then takes a reference to the updated record. The timeline keeps the record when the exchange waits for input between turns. Ordinary text, tool output and usage update in-memory records until settlement. [Provider events](../../rust/crates/forge-harness/src/session/provider_events.rs) · [Shared record updates](../../rust/crates/forge-harness/src/session/exchange/timeline_updates.rs)

An open [Transcript](../../rust/crates/forge-transcript/src/transcript.rs) keeps source blocks, display resources and expansion choices. A message append updates the existing block from its byte offset. A role or visibility change can replace the containing entry. The transcript commits source edits before installing their action targets and other resources. At the next flush, it applies pending changes to the visible document and retains the resulting patches for synchronization. A client that falls behind the retained patch chain receives a snapshot. [Entry updates](../../rust/crates/forge-transcript/src/update.rs) · [Visible sections](../../rust/crates/forge-transcript/src/sections.rs) · [Buffers and rendering](buffers-and-rendering.md)

For a tool output append, the exchange records the prior byte length and shares the committed stream with the transcript. Readers share UTF-8 chunks, including the newest one. A writer extends an unshared tail when the new text fits, or links a new chunk that holds the whole append. The transcript checks the offset against its own length and borrows the new bytes from that tail. A collapsed tool retains the output for later expansion. An expanded tool refreshes the affected body chunks and paging controls. A replacement discards the parsed prefix. [Output storage](../../rust/crates/forge-output/src/lib.rs) · [Exchange edit](../../rust/crates/forge-exchange/src/tool.rs) · [Tool updates](../../rust/crates/forge-transcript/src/update/tool.rs)

A file change renders as a folded heading with its counts. The transcript asks the shared diff view for the body when the user opens it, so a streamed edit never builds rows that nobody has asked to see. [Change headings](../../rust/crates/forge-transcript/src/rows/changes.rs) · [Diff view](../../rust/crates/forge-transcript/src/diff_view.rs)

Expanding a section, loading another page and changing diff controls advance the same transcript revision as incoming output. Neovim serializes those requests with synchronization. After a successful view change, it preserves the reader's position through the next document update, even when it also carries live output. Later updates follow the tail again in windows that still show it.

`SessionTimeline` changes entries under its lock. The loop collects the resulting revisions and status changes while applying provider events, then passes the typed changes to `SessionOutput` outside the timeline update. Session output batches ordinary changes in memory for 64 ms from the first pending change, keeping the newest document revision and the newest included status. After the session flushes the pending transcript changes, `SessionOutput` encodes the surviving revision as a `document_changed` event. Neovim then requests patches for its own revision. An ordered handoff tries the flush immediately. If rendering fails, the handoff still carries committed status and prompts Neovim to sync, where the invalid transcript can report that it needs reopening. [Pending updates](../../rust/crates/forge-harness/src/session/pending_updates.rs) · [Document updates](../../rust/crates/forge-harness/src/session/output/document.rs) · [Session events](host-and-protocol.md#session-events-and-reconnect)

The session assembles entries, status and task notices from its shared components. An explicit reconnect reads committed metadata and combines the latest client snapshot with the input revision and event cursor. The ordered output path holds later events until it queues the snapshot response. [Snapshot capture](../../rust/crates/forge-harness/src/session/reconnect.rs) · [Session output](../../rust/crates/forge-harness/src/session/output.rs)

## Saved history

Admission commits the opening and its summary row together. Settlement fills the summary and keeps the final response address tied to its original body. A detached exchange without a committed result shows its opening with an interruption label, or a cancellation label if it recorded Stop. [Storage boundaries](harness.md#durable-storage)

On attachment or a request for older history, Harness captures the page request under the timeline lock and releases it before reading. It checks the saved-history revision and layout settings again before installing the page, and an older page must still match the open document and its cursor. Harness merges the page with the current live entries by exchange ID. Streaming can continue while the saved read runs. [History pages](../../rust/crates/forge-harness/src/session/timeline/pages.rs)

The interactive attachment uses the transcript window height to size the newest page. A page for a known root session reads exchanges with their summaries and bounded text prefixes, notice headers, and standalone compactions in one SQLite snapshot. Those three queries defer full message bodies and fold details. A saved fork also resolves its pinned ancestry. Harness borrows the read-only store and leaves row ordering and notice grouping to the storage reader before rendering the page. Scrolling back or navigating to an earlier prompt can request the next older page. [Read store](../../rust/crates/forge-harness/src/history/read_store.rs) · [History queries](../../rust/crates/forge-history/src/reader.rs) · [Saved row rendering](../../rust/crates/forge-transcript/src/history/entry.rs)

When another process holds the session lease, Neovim opens a read-only copy through `session.transcript.get`. The host keeps one shared timeline per saved session beside its live sessions. Document requests can open or update either timeline through the same owner. The copy therefore shares paging, folds, diffs and child navigation with a live transcript, while the host takes no lease and writes no history. It reads the newest page first, and synchronizing never rereads history. Trying to take control again reads the history into the same document, so open folds and the reader's position survive. The host drops the copy when the editor closes it or the session becomes live. After a host restart, the reader reopens it. [Saved transcript](../../rust/crates/forge-harness/src/harness/sessions/saved_transcript.rs) · [Saved view](../../lua/forge/views/harness/saved_transcript.lua)

Exchange summaries carry the totals for their Questions and Agents folds. Opening a saved fold reads the selected section's records in a read snapshot. Expanding live **Edits · plan files** builds the comparison on a read worker from structured edits captured in memory. Expanding the saved counterpart reads the settled changes. [Saved folds](../../rust/crates/forge-transcript/src/sections.rs) · [Diff loading](../../rust/crates/forge-harness/src/session/timeline/saved_diff.rs)

The timeline marks the boundary between inherited history and a fork's own entries with a standalone divider. Enter anywhere on the divider opens the source session. The divider stays on one row by shortening long source names and dropping the age when space is tight.

The session relationship supplies the source ID and the fork's creation time. When opening or previewing saved history, the host reads the source name from the session row that the lineage query already joins in the page's snapshot.

## Exchange content

An exchange groups an opening request, steering messages, reasoning, tools, child summaries and the final response. An event still identifies its original exchange after a later one starts. The parent `Thought` fold shows child activity summaries. The reader opens a separate child transcript to inspect the details.

Native child events carry a binding-scoped identity. The session filters full private reasoning before display and retains the last committed child state when a mismatched event arrives. A missing turn link or lost provider connection can leave the detail and outcome incomplete. [Child events](child-agents.md#child-events)

The parent uses compact child summaries for its Agents fold and spawn activity. At settlement, the writer saves the parent exchange for each child and stores the child's turns and items under its own ID. Opening a saved Agents or Thought fold reads the child summaries for that exchange. Thought uses the summaries' start times to place spawn rows among other activity. Previously active children appear incomplete if the provider stopped reporting before a result. [Settlement writer](../../rust/crates/forge-harness/src/history/settlement.rs) · [Child summaries](../../rust/crates/forge-history/src/timeline/children.rs)

Live and saved Thought folds use the same rules to place commentary boundaries and summarize tool groups. Live tool updates can refresh an existing group heading. Saved rows supply the recorded calls to the same summary. Spawn rows link to the corresponding child transcript. Codex child interactions appear as notices under the owning turn's commentary, with a folded message body when available. Consecutive spawns or consecutive interactions of the same kind share a collapsed group. Harness records interaction notices and their bodies at exchange settlement, and the final response selector considers assistant replies separately. [Activity rows](../../rust/crates/forge-transcript/src/rows/activity.rs) · [Tool groups](../../rust/crates/forge-transcript/src/tool_group.rs) · [Saved Thought](../../rust/crates/forge-transcript/src/history/entry/thought.rs)

The transcript keeps interim replies in the Thought fold and places the confirmed final reply outside it. Interrupted assistant messages remain in history but do not appear as completed answers. A suggestion preview uses the captured source and edit coordinates, so a later worktree change cannot silently change the proposal.

### Linked source excerpts

Harness verifies a linked quote against the workspace file before adding context.
The session view keeps the verified source and expansion state with the message.
It draws line numbers in the gutter so copying code omits the numbers.
Excerpts share gap controls and highlighting with diffs. Expanding a gap reveals
lines from the same source snapshot and preserves the authored message.

The transcript and review renderers share one fold constructor for a single block. Each caller chooses the preview boundary and whether the fold starts closed. The editor applies the resulting range and preserves the reader's selection during deferred updates.

## Node state and paging

The transcript tracks expansion by node identity. Reflow can change screen rows without losing the selected exchange. A page request addresses an existing node and revision. Obsolete replies cannot attach output to a replacement node. Closing a fold removes its visible descendants while keeping their expansion choices.

## Check results

An admitted check starts with one queued record shared by the scheduler and the timeline. The supervisor adds its start event when launch admission succeeds. Cancelling a queued check settles its record without a start event. When a live exchange is owed a result, Harness prepares its input message before the storage write and publishes it after commit while the writer lease is still held. Running checks and outstanding results can keep the exchange open after a provider reply, which remains commentary until the provider receives those results. The saved reader uses the recorded check and turn order to find the final response. The Checks section groups outcomes and exposes diagnostics and output on demand. The transcript hides the internal messages that carry those results to the provider. [Project checks](project-checks.md) · [Check history](../../rust/crates/forge-harness/src/history/check.rs) · [Check supervisor](../../rust/crates/forge-harness/src/session/checks/supervisor.rs)

## Status

Harness keeps the live phase and concurrent activity separate from the chronological entries. A status update can change the status document while leaving the transcript revision in place. [Session timeline](../../rust/crates/forge-harness/src/session/timeline.rs)

The editor uses the latest status for animation, hints and response reveal. A running implementation's status carries its execution ID, comparison revision and summary fields. Full comparison evidence stays in memory for the transcript renderer. Cancellation updates status and transcript from the same decision. Acknowledging Stop ends the visible work while provider cleanup continues.

The status document supplies the review key hint. The artifact shortcut reads the pending plan ID from the session phase or the active plan after a paused restart. It can open review before the status window renders. Activating a transcript row instead opens the revision recorded on that row.

When the reviewer saves a change request, PlanReview captures the visible discussion through the selected reply. The planner receives the source and discussion context. The timeline uses the separate message text, roles and review addresses to group each comment with its own discussion. Opening a saved revision fold reads that snapshot from the notice's review artifact. It never needs to replay the discussion session.

The live [child agent](child-agents.md#child-events) status uses task names, reported execution settings, and optional reasoning previews from the in-memory child exchanges. The status renderer uses the delegation tree and shared settings to group agents, then chooses a layout for the available width. The editor animates the clocks and spinners in that layout.

Between turns the session checks whether the task's next input, queued user input or manual compaction can start. If work is ready, it keeps the status pane open with `Working` and no elapsed clock until that work starts. It recalculates the status when admission or cancellation changes whether the next operation can run.

A provider can supply a reason for a pause in the active turn. Neovim displays it alongside the working indicator until the provider clears it, message or tool activity resumes, or the turn completes. Pause text stays in live status.

## Usage and durations

The exchange clock measures active work. It pauses during required input and permission waits and stops before finalization. Overlapping tool intervals count once toward total tool time. Provider throughput requires native call timing. Missing timing leaves the rate unavailable.

For running headings, tools, tool groups, checks, and child agent rows, Rust attaches `LiveClock` metadata instead of rewriting text each second. Lua renders and ticks those elapsed labels locally on the render loop, and Rust replaces the clock with static final durations when work settles. Spinner frames likewise update decorations independently, so animation does not change the transcript text.

## Transcript window and pickers

Before committing the first patch or snapshot in an update, the editor checks which transcript windows show the bottom of the timeline. Only those windows follow live output or reveal a completed response. Checking before the text changes lets the editor distinguish new rows from a reader scrolling up, even when the prompt has focus. Session selection and the session handling a callback can differ. A background reply therefore cannot decide which composer receives the next submission.

When switching sessions in place, Neovim prepares the target transcript in a hidden window. The current panes and picker stay visible until the target can replace them together. A superseded switch discards its hidden window. Leaving a session retains its buffers and draft for reuse. Deleting it releases its document, subscriptions and buffers.
