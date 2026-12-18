# Harness timeline and presentation

A transcript that Lua assembles from provider events can disagree with durable history, and a large tool output can freeze the editor. Rust therefore projects the session into one ordered timeline and publishes changes as revisioned operations, and Lua renders only what it receives. Provider lifecycle events never change transcript records in Lua.

## Timeline stream

`forge-harness/src/buffer/projection.rs` places transcript entries and sections
and registers their actions. `forge-transcript` renders message and tool blocks,
formats session events and compaction details, and composes exchange and child
headings for live and saved views. Both child paths supply `AgentResult` with
the child's measurements and the parent's display preferences. Harness samples the exchange clock
and tool intervals together for live headings. Saved projection supplies the
committed measurements so reopening history does not advance those clocks.

For inline discussion answers, `forge-exchange` captures the active clock and
tool totals in `CommentAnswerActivity`. The transcript renderer styles the first
sentence of the thought and marks its byte range. The broker records usage and
publishes the answer with those display facts.

The check owner captures `CheckRunFacts` before rendering. The Checks heading
counts definitions and cases. The Tests category shows runs and case totals.
`forge-transcript` measures run columns within each category and marks the
outcome and missing-case count on the unwrapped heading. Harness uses the same
span mapping as the line-change counts to color each wrapped row.
The renderer consumes
the diagnostic and format results from `forge-checks` and sends file targets
and nested rows to the owning document. It never runs a check
or reads the history database. The session view owns open document state
and output exports. Harness controls publication and retains the source of
each pending Markdown attachment.

### Open document state

Harness keeps one `SessionPresentation` per session. Its `OpenSession` selects
the entries to deliver and owns live check runs, action dispatch, syntax work,
and saved page acquisition. It passes rendered entries and measured activity
to `forge-session-view`. The view owns the canonical `TranscriptDocument`,
its entry and block indexes, and the loaded `SectionProjection`. Independent
windows register their own input sequences and widths against that document.

`OpenPresentation::sync` borrows a contiguous sequence of visible patches
from the requested revision. A gap requires a snapshot. A streamed message
can replace its active fragment while retaining completed siblings, and a
width change can reuse a tool output cursor. Harness schedules the next
publication and samples the clock.

### Visual publication

The interactive session applies each accepted observation to the resident
timeline and source document in order. The presentation accumulates affected
sections and refreshes the visible document once per batch. The first pending
notification starts a 64 ms window. Further changes keep that deadline, and
expiry wakes the session driver even when provider output is quiet. The driver
publishes the latest revision through `document_changed` after the refresh.

Neovim requests patches from its last applied document revision. A sync can
refresh pending changes early, so the sync following a fold expansion can
include both the expanded rows and provider output already applied to the
same document. Stop, a committed rewind, and the exchange hand-off can also
request an early refresh. Command acknowledgements and actionable notifications
follow their own delivery order.

### Saved timeline hydration

`forge-harness-storage` writes settled exchange measurements through
`exchange_summary::record` in the owner's transaction. Its `projection`
queries read the visible openings, summary rows and child results under one
SQLite snapshot. Text lives on the record that owns it. The reader batches
opening and response prefixes by identity and loads expanded body pages and
artifacts on demand.

Harness combines those records with their visible questions and notices.
It supplies the committed measurements and the viewer's width to
`forge-transcript`. Saved rows sort by display timestamp, then by row kind and
stable row ID. Owning IDs place questions and approval notices under their
tool and plan submissions before the response in their own turn.

The inline discussion read uses the fork's opening input to bound its saved exchanges. Each completed exchange supplies its opening prompt and the response identified by `exchange_summary.response_stream_id`. The reader gets both bodies and their stream identities in one SQLite statement. The source lookup returns only discussion links, so opening a source view can defer message reads until a user expands a card.

While the card is expanded, the editor samples the fork's resident status on
status notifications and clock ticks. The shared status renderer uses the
card's interior width. It adds the exchange's resident tool counts to the
working row and clips the styled thought to the remaining display cells.
The editor matches the block to its exchange before
redrawing and reloads saved history when the exchange settles. A detached
exchange uses the same outcome projection as the saved timeline. Without a
saved answer, an interrupted or cancelled exchange shows **Interrupted**.

The host samples an unfinished exchange from its resident presentation. The
same query includes that exchange's admitted prompt and shows progress until
the saved summary owns the response. If settlement wins that race, the query
returns the saved response in the same row.

Enter or `.` on an inline prompt or progress row uses the exchange's stable
`:prompt` or `:summary` block in the live transcript. A queued exchange may
have only its prompt. Answers resolve their stream in a saved snapshot.
The editor reuses an open live timeline for the fork, returning to Main and
synchronizing if the block has yet to render. Otherwise it
tries to resume the fork through the same session opening path as the session
picker. A lease conflict opens or refreshes a saved timeline at the addressed
block. If a later jump acquires the lease, the editor adds the composer in
that tab. The discussion retains its configured workspace access and the
editor's active session for source actions stays selected.

When a jump leaves its source window, the editor records the departure in
that window's native jumplist and links the destination window to the origin.
The timeline's jump-back command consumes that link before falling back to
timeline or native jump history. If the source buffer changed, the return
uses the source window's current cursor rather than restoring an obsolete row.

The read-only Harness view uses the same indexed projection after a lease
conflict. It renders the committed facts available at open, including the
recorded state of an unfinished exchange. The buffer owns its cursor, fold
choices, and loaded ranges. Each demand read validates the saved target within
a short transaction and returns only that section or body. A changed target
leaves the displayed rows available until the user retries opening.

A fork starts with the completed exchanges it inherits through the selected turn. The provider copies its native conversation through that same turn.

Writers commit the facts a historical row, fold, or target needs with the observation or workflow transition that changes them. The hydration regression exercises the transcript, preview, and historical detail readers against the entity schema.

Live activity and the saved message writers share the rule for which provider
messages can supply assistant prose. Each append or replacement updates the resident message at its existing
position and reaches the presentation scheduler from memory. The message
writer saves the complete body once on item completion. Successful turn
settlement also saves any remaining completed text when the provider omits
an item completion. Interrupted messages retain their identity without an
unfinished body in history. Reasoning summaries supply the live status preview.

The open Main transcript keeps the reader's explicit fold expansions when a resident exchange settles. Live and saved Thought use the same commentary boundaries and fold builder. The builder assigns the final fold IDs before linking children, so the editor can follow the parent chain from each activity row to the exchange guide. Task outcome notices appear beneath the activity fold and final response.

The first content block of each exchange carries `exchange_opened_at_ms`. Live projection takes this from the exchange creation time. Saved projection uses the opening record already loaded for the page. Neovim formats the timestamp in local time, so reopening a session preserves the original start time.

Thought merges saved tool calls, skill and instruction reads, commentary and earlier answers, steers, and compactions in display order. A saved tool shows its identity, outcome, and structured file changes in its original position. Raw output is available from the live session owner.

Steering rows take their prompt color from the turn that accepted them. The live exchange carries that turn's access label with the input, and saved Thought reads it through the steer row's turn reference.

Saved question headings resolve their set through the exchange shown in the transcript. An answered opening addresses its original set through the saved opening relationship. Activation presents the saved wording, choices, and discussion in a read-only picker. Live question actions continue through the session's question workflow.

The exchange indexes steering rows in source order and tracks waiting inputs
separately for status and settlement. Native echoes resolve through submission
and invocation identity. Indexed history retains the echo's native item, text,
and settlement under its original turn. The canonical prompt supplies the
visible row and source boundary. A restarted submission can confirm several retained
inputs. Completed answers are indexed by turn and source order, so a
steering receipt can find its prior answer, follow-up boundary, and nearest
check input without walking unrelated nodes. History load and structural
reanchoring of replaced history rebuild these indexes. A failed checkpoint
commit restores waiting membership with each input's prior consumption state.

Exchange nodes occupy stable slots in an ordered tree. A move changes the
order links while keeping the node in its slot. Rendering borrows bounded
ordinal ranges, and the wire and durable hydration formats still carry an
ordered node array. Moving a consumed input changes the order keys for that
input and its entry. Replacing an early native echo keeps its source slot and
updates the indexes for that slot. Unrelated commentary, checks, and tools keep
their indexed owners.
Each commentary indexes its latest tool group by turn while keeping group
order in the history. Loading reconstructs the index, and a rejected admission
removes an added group from both the order and the index.

An addressed user acknowledgement updates its retained root and the input's
staging membership. It can append at the tail, insert before dispatched
output, or replace the native echo that reserved its position. The
replacement keeps the echo in its native turn and transfers any reserved
follow-up marker to the input. A steer awaiting consumption changes
staging without rebuilding its transcript blocks. A consumed input uses
the root's transcript projection. Incompatible projections reconcile from
committed source state.

Native consumption updates the original turn item and the affected steering
rows in the retained root. The consumed row moves to the recorded tail,
including when it opens a follow-up section. Restarted rows keep their
positions. Staging removes the confirmed rows by input identity.

Late skill and instruction reads resolve their original native turn from
normalized history. The store appends new read identities to the original
exchange's source tail. A compatible retained timeline updates that exchange
without republishing the current session status. Native completion still closes
instruction-read admission, while host skill evidence may follow settlement.

When task execution replaces a report, it stages the new artifacts and moves
the report's retained slot after them. If the task commit fails, the exchange
restores the prior report and its exact entry position, then removes the
staged artifacts.

Active exchange compaction publishes its committed source row by exchange
identity. A matching retained owner appends a new tail row or updates the row
at its existing position, then publishes the resulting status in the same
revision. An incompatible source boundary uses normal reconciliation.

An ordinary admitted root opening publishes its own timeline entry before
the execution-state snapshot. That snapshot takes the current phase from the
admitted exchange and reads only the historical fields it sends to the editor.
An indexed user opening commits the prepared input receipt with the opening,
before publication. If the owner is lost before requesting a native turn,
recovery retains the interrupted exchange and retires the linked receipt. An
explicit Stop or queue return can still restore the draft through that receipt.
Initialize, resume, and reconnect responses use the indexed client state read.
The editor requests transcript rows separately through the document interface.
Explicit session snapshots still reconstruct the timeline and continuation
choices for internal consumers.

### Summary-backed transcripts

Each settled exchange has one `exchange_summary` row keyed by its exchange ID.
Its opening and closing event IDs preserve the local order and source boundaries.
The typed summary contains the width-independent data for the collapsed exchange,
including its displayed metrics and stable fold references. Exchange closure
commits the summary and the closing record together before publishing the
collapsed exchange to Lua. Subsequent changes to its collapsed presentation
update the summary under the same exchange identity.

For a failed exchange the transcript renders the saved close diagnostic once as
plain text in the results, preserving line breaks. The workspace comparison
uses the recorded checkpoints independently. A provider refusal can accompany
a valid comparison, and its explanation says nothing about which edits landed.

Opening or reopening a document reads every current local exchange summary in
order, along with the active exchange and any standalone notices. This read
needs no replay of completed exchange contents. Rust retains full details for
the active exchange and most recently completed live exchange. A cold resume
uses SQLite for completed exchange details, and expanding an older exchange
does not add it to that live cache.

The first view starts completed exchange folds closed. An expansion reads the
addressed exchange, conversation section, or fold and returns all direct children
in source order. Nested folds keep their own load boundaries. A tool fold can
therefore list every tool while each tool's output remains unopened. Scrolling
moves through the loaded summary rows. Width changes and subsequent syncs keep
fold and cursor identities while refreshing changed content. Collapsing a
historical fold removes its materialized detail rows from Neovim and releases
the corresponding loaded detail in Rust. Re-expansion loads the addressed fold
again from the live detail cache or SQLite.

Live and settled task openings use the same heading layout. The fold starts
after the last wrapped heading row and covers only the opening's detail.
A notice without detail has no fold. Settled openings load their detail from
the recorded opening on demand.

Fork lineage selects inherited exchanges. Saved pages, live insertions and
late summary refreshes order exchanges by their original creation time
(`opened_at_ms` in SQLite), with row kind and numeric ID breaking ties.
Settlement and refresh time do not affect position. The stream publishes
status alongside transcript updates, but the status buffer owns its rows.
It contributes no empty transcript entry or insertion anchor. An active
declaration comparison still contributes its own fold.

A transcript notice with a causal exchange stays with that
exchange. The standalone notice query serves compactions with no exchange and
idle task clears. Rename changes session metadata. Settings failures can notify
the current view as they happen. Settings success, cancellation, and interruption
produce no notice. A background-session failure can notify the current Neovim
session upon delivery. Neither failure becomes transcript history or a replayed
notification.

Periodic execution scans update task progress. The phase resolver borrows the
execution record and retains display progress only in the working phase. A
paused execution still supplies the pause state when the session is idle.
Child-wait count updates
change the parent status without a history write. Starting or ending a child
wait commits its blocker membership and activity timing together. The
retained root applies the occupancy change and refreshes its heading and
status after that commit.

Indexed history records question, approval, and child wait changes under their
exchange. Each write validates the committed membership and clock before
appending the change. The same transaction records the elapsed coordinates
needed to restore overlapping waits. Reopening applies the visible wait
changes and restores the clock at the requested cutoff. The exchange retains
terminal approval reasons so restored tools can show their original decisions.
An accepted input or task start records any child-wait release with its receipt.
Question and approval waits remain attached to their own observations.

The editor keeps the host's input snapshot for reconciliation but uses each
entry's purpose to exclude host-generated work from the user queue and steering
lists. The host still schedules that work and publishes its status independently.

Each session controller owns one `TimelineStream`. It compares stable entry identities and emits ordered `insert`, `replace`, `remove`, `tool_output`, and `message` operations under a monotonic revision. Initial load, reconciliation, resume, and preview carry full snapshots, and streaming carries only changed items. Prompt submission creates no Lua-owned interaction: broker admission emits the first patch, with the durable interaction and a `Working` status. Provider deltas for one owner coalesce on the leading edge: the first delta after a quiet period passes at once, and later deltas merge until 16 ms after the previous emission or 64 KiB. Deltas that queue behind a publication in flight merge again in the session inbox and in the foreground collector, so a slow publication yields fewer, larger updates instead of a backlog. `owner_core_log` records no output deltas.

Insert and replace operations carry the entry identity. Buffer projection
borrows the changed entry from the timeline during that revision. Consumers
outside the presentation owner receive the status and review-answer activity
captured in the patch alongside that identity.

Ordinary root admission reads the committed opening by exchange identity and
inserts that record at its chronological position. It publishes the opening
and working status together. Synthetic
openings keep the structural path. Ordinary resumes and committed question
waits first try their retained owner. If that owner declines, the broker
fences queued writes and moves the normalized record into its known slot.
A missing owner falls back to the structural snapshot.

The exchange reducer supplies accepted message starts, appends, classifications,
and completions to the projection by native turn and item identity. The
projection installs the affected record in place. An append checks its prior
byte offset and sequence before adding text. The renderer updates an existing
prose block directly. The latest visible assistant message occupies the live
output slot, including prose the provider has yet to classify. Its first text
can fill a vacant slot with one indexed block insertion. If a completed Tools
group was current, the insertion also settles its folds. Subsequent deltas
update the same message. When another message starts, the layout keeps the
earlier text in Thinking. A change of role can change the marker, formatting
and activity ownership without promoting a message out of a fold.
Markdown fragments update independently until the complete message replaces them.
Hidden message changes leave the visible revision intact unless they change
the status row.

The first ordinary tool can extend a standalone Thought at the end of the
active section's activity fold or in the progress block. The host verifies the tool's original
commentary owner and inserts only the Tools branch. It keeps the Thought's
text, links, syntax, and node identity while updating its fold and the
enclosing summary. The loaded view keeps the reader's expansion choices.
An adjacent command in a retained native-observed Tools group uses the
parent transcript entry's display identities. The host verifies the child
summary and enclosing folds before adding the command to the group.
The first visible activity item can likewise fill the retained child
summary. The host checks the live observation, the exact first source
item, and the ancestor folds, then materializes only the new prose or
Tools branch at the child's existing indent.

Instruction and skill reads append their source rows at the validated tail of
the original root or managed-child exchange. The timeline updates that owner
in place. The buffer refreshes the containing entry or scoped child view and
keeps other owners and document views intact.

Indexed history commits an ordinary read introduction and the exchange's
elapsed time together under the original local turn. Exchange hydration
merges visible read introductions with native items at their event positions.
The reader restores the row identity and file action from the recorded path or
skill reference. File content stays on disk until the user opens it.
Indexed transcript expansion places read rows beside the Thought that precedes
them, outside its tool fold. The addressed section retains the same activity and
tool identities when the document reloads it.

Native model confirmations and diagnostics also target their original turn.
Only a diagnostic changes the transcript revision. The winbar still follows
the latest root turn and its active provider binding.

Execution amendments publish a committed artifact and review event when the
retained source boundary agrees. Historical recovery moves an already loaded
exchange into its known timeline slot and carries its derived events and
questions forward. Missing topology uses session reconciliation.

The first ordinary tool in an empty terminal conversation section fills its
existing activity heading with a Thoughts subtree. The heading keeps its
identity, and the loaded transcript applies the usual fold defaults to the
new subtree. Consecutive admissions in the same visible Tools group can
extend that group at the previous call's fold endpoint. The transcript moves
the group and enclosing endpoints that shared that boundary. The previous
call keeps its own fold and identity. An open group receives the new child
blocks, while a closed group updates its heading and retains the full tool
source for expansion. Layout changes and partial loaded sections retain
their entry projection path.

The foreground broker consumes `TodosChanged` for the current root turn and
provider binding. It coalesces changes during a read into one follow-up read
and discards stale replies. An empty list, a failed read, or retirement of
the foreground turn clears the rows. The session presentation retains the
latest list across document closes while that turn remains live. Saved
history and child views omit these rows. Todo changes leave transcript
revisions and folds untouched.

Plain prose appends carry the accepted byte range into transcript projection.
The block retains its prior byte offset and trailing newline count, so the
renderer can replace the affected physical rows while preserving earlier
pages and fold boundaries. A complete inline math delimiter on the last
source row can replace that row after split delimiters have streamed through
the tail. Changes that can affect earlier rows or target ownership still go
through the full Markdown renderer.

A timeline entry owns its projected exchanges. A live replacement updates the
addressed exchange inside that entry, with the other exchanges and their
delegation rows retained in place. Each managed child exchange belongs to the
parent delegation that admitted it. The child view uses a run index to read
those exchanges in task order across parent entries. After an assigning
exchange moves to saved history, the live timeline can retain the child run at
the top level for selection and updates. Main projects the saved Agents link
and leaves the child's blocks to the selected child view. The same rule applies
when rebuilding or updating the open transcript, so following the saved link
can install the child's blocks under their original identities. Preview and
fork capture move their loaded exchange records into the projection.

During structural replacement, the projection indexes source node identities
once to carry forward projected questions. It shares immutable plan and
session event records with the prior projection and merges the retained session
events in one pass after ordering them by anchor, time, and identity.
A root turn start appends its turn to the existing projected exchange when the
source boundary agrees. The transcript can rebuild that entry's layout for the
new turn while the timeline retains its prior content and derived rows in place.
An ordinary continuation resumes the retained root when its prior clock,
phase, source boundary, and selected steering receipt bindings agree. The
timeline updates those steering indexes and the clock in the same publication
as the session status. A changed input owner, structural admission, or missing
predecessor uses reconciliation.
Rebinding a steering receipt updates the retained index without advancing the
visible revision when no displayed lifecycle or status changed.
Foreground question waits apply the committed clock and wait intervals to the
retained exchange. The timeline applies question rows from the same question
snapshot before it publishes the exchange and session status.
Instruction reads and confirmed skill reads append their committed source rows
to the retained root or managed child. The replacement notification keeps its
wire shape and carries an internal owner for transcript projection. An open
child transcript updates only when it contains the addressed exchange.
Usage reports update the resident accounting of their owning exchange. A
change to the displayed totals refreshes its heading. Closure records those
totals in the saved summary, and an addressed late correction updates it in
place. A tool
keeps its original turn and item address even when commentary anchors it in
the display. Answer selection finds the latest eligible answer in exchange
source order, applying the question-branch filter where needed. A response
waiting on checks appears after the named results complete.
Active managed children use their exchange identities for usage and tool
lifecycle updates. The parent transcript and a scoped child view resolve the
same exchange through their own entry positions. A tool change also updates
that child's status counters. A ledger restored from history accepts a prepared
usage edit when its accounting inputs match the source ledger.
The timeline indexes the route and slot of each projected exchange when it
builds or replaces an entry. Item updates follow that route through delegation
keys or child positions directly, including provider-observed descendants.
A committed observed-child edit names the original binding and exchange and
the prior publication boundary. A matching retained child applies the local
message change, tool byte change, or addressed exchange replacement, then
advances that boundary. A first message or tool checks the retained item
count and source predecessor before admitting its row. A tool also checks
the commentary group that will own it. Later tool metadata and completion
validate the original turn state and output prefix before updating the tool.
Native turn completion checks the retained source and item boundary before
settling that observed exchange in place. Both paths apply the prepared
record from storage after validating its predecessor. Usage and turn
metadata apply their committed edits to that same owner. Instruction reads
append at the retained source tail after checking the original turn and clock.
Host receipts also verify the retained host evidence before updating approval,
retry, or file-change state. A pending file change can appear on the child
before its owning native exchange is admitted.
Evidence with no displayed effect keeps the current revision. The child
summary has its own indexed route before any turn arrives. A lifecycle
summary updates that owner without revisiting root inputs or managed views.
The transcript replaces one heading block when the new text fits it and the
body and fold defaults still agree. Structural admission and a missing or
stale projection recover from the committed snapshot.
Task-start notices attach directly to their owning exchange. An ordered append
updates the live node index. Saved history reads display rows by exchange and
uses their timestamps and stable row identities for order. Owning row keys
place nested items beside their original tools.
The transcript keeps the newest exchange and the two preceding exchanges with
final assistant prose unfolded. The timeline maintains ordered response indexes
for the root and each managed child, so choosing this window does not scan old
entries or their messages.
When rendering an exchange, the layout resolves Thinking groups against the
source node order before moving those same node references into their display
sections. It resolves message owners through the exchange and turn indexes
and looks up each tool by its turn and tool identity within the selected nodes.

Full timeline reconciliation matches top-level entries through the identity
index. It removes moved and retired rows in descending position order before
inserting the new order. The stream caches comparison values for status and
check rows, whose regular updates reuse them. History rows compare when
reconciliation keeps their position. The comparison accepts identical
serialized bytes and checks JSON values when object field order may differ.
Equal visible entries keep their revision while adopting recovered runtime state.

Live question projection reads the owning exchange's current question records.
It uses indexed asking calls and delivered replies to prepare rows at
stored-node boundaries. The timeline applies an answer or
discussion revision directly to the presented exchange. It updates existing
rows in place when their identities and anchors match. An insertion, removal,
or move merges question rows with the source sequence once. Full exchange
replacement shares retained question payloads and frozen check evidence
while it validates anchors and check ownership.

`TimelineProjector` combines interactions, plan lifecycle records, and executions into one ordered presentation, placing plan events by their `ExchangeAnchor`. An anchor counts only stored nodes: `ExchangeNode::is_derived` excludes plan events, timeline events, and the question rows `question::project` inserts, so a projected question never shifts a plan event. The live path rebuilds an exchange through `plan::event::replacement_exchange`, which applies current question rows when available and otherwise carries them after their previous source nodes. It inserts plan events at their anchors, so a live update and a snapshot order the same rows identically. Before both rules held, a revision's `Plan submitted` row moved above its artifact on every live update and back on the next snapshot. After `plan_submit` commits, the live timeline appends the optional comment resolution, artifact, and `Plan submitted` event to the retained exchange when its source boundary agrees. The lifecycle record is stored beside the exchange, and the live and reopened timelines use the same conversion to place its row at the committed source boundary. Receipt replay or a source boundary mismatch uses reconciliation. `ExchangeLayout` keeps provider activity inside the activity fold and renders artifacts, plan submissions, verification results, and checkpoint changes before the final response of the turn that produced them, including a plan submission recorded after that response. Once a later turn of the same exchange begins, as in a continued plan revision or a resumed interruption, its results stay in source order after the earlier response, so a revision never appears above the answer that preceded it. An execution transition or resolution recorded after the response's turn ended, such as a plan revision the user accepted between two turns, is no result of that turn: `ExchangePlanEvent::occurred_at_ms`, copied from the durable record, tells it apart from a submission at the same source boundary, and it stays after the response. A check run has one owner in the transcript. The runs that commentary of the first response's turn owns are drawn once beneath the activity fold, as the exchange's results, and `ExchangeContentView::take_checks` removes them from that commentary, so an expanded live Thought shows no second `Checks` row; a later turn's commentary draws its own runs where they ran, before that turn's response. Check runs and session events get a `TimelineOwner` at creation, either the session or an exchange position, and that owner never changes.

Transcript and tool-output requests share `forge.infra.request_completion`, which settles each request once across response, timeout, and late response. It retires the timer before consumer callbacks and always runs the ownership finalizer, even when a callback or its error reporter throws. The transcript dispatcher releases its active slot in that finalizer; transient retries retain their queued request behind a separate retry gate. Neovim closes a `vim.defer_fn` timer before invoking its callback, so timeout settlement never closes that handle again.

## Exchange content

The host records the selected access when it admits an exchange opening so the prompt has its color before the provider acknowledges the first turn. Turn headers retain each dispatch's effective access for history. The timeline displays the authored prompt text. Prompts under `r` or `rx` use the green highlight while retaining their semantic marker for navigation and response reveal. Writable and older unlabeled prompts use salmon. The composer and winbar permission code use the committed access from the current session snapshot. A code containing `w` uses salmon. A read-only code uses green, including when it has an approval suffix.

Indexed history retains policy changes with the native start of a replacement turn. Replacement activity appears under the original exchange opening.

The resident owner applies each output append or replacement to the addressed
tool. The timeline uses the accepted offset to update the visible prefix and
rebuilds a missed update from resident state. The history writer receives
tool lifecycle facts at their admission and settlement boundaries.


The active root projects accepted tool admissions, execution starts, background
transitions, and completions under the tool's original turn and commentary
owner. Completion preserves existing output and changes unless it supplies a
replacement. Visible transitions reproject the containing entry and update
the working status when its running-tool label changes. Buffer projection
uses its cached steering and response-settlement state for lifecycle patches.
An open child transcript advances its revision using the existing rows.
Backgrounding keeps the current visible revision.

In an open primary transcript, an existing tool's execution start and a
successful completion that preserves its output and fold ownership refresh
the tool row, Tools group heading, and Thought heading by block identity.
The visible group retains its tally and occupied intervals. The Thought
heading retains its workspace counts and activity label inputs. The update
keeps the tool's raw and parsed output available for expansion.

Staging retains input ownership and unread steering by root exchange. A
timeline patch refreshes the affected owners and preserves the timeline
order of their waiting inputs. Removing one owner leaves a shared input
hidden while another owner still displays it. When the last owner leaves,
staging suppresses that input until the pending snapshot drops it.
Input and width changes render the status sections from
borrowed input text. Prose and tool patches leave staging in place, and the
status document updates staging, todos, and phase independently. Each
occupied slot owns one block and neighboring blocks share one blank row.
The todos block keeps one physical row per item in provider order. The
editor wraps long rows and animates the leading glyph of each active item
using the same spinner decoration as a running check. Pending items show
`○` and completed items show `✓` without an overlay.

The exchange keeps a running-tool index ordered by start timestamp and
transcript position. Status reads its last item. Admission, start, and
settlement update the affected positions, and reopening restores the index
from the tool records.

The Thought heading and agent summaries read occupied tool time from the
exchange's interval index. Each tool transition changes only its endpoints.
The index measures overlapping calls once, includes detached calls, and uses
wall time for the whole exchange when an executing call lacks active-clock
evidence. Retained projections share the index's untouched subtrees.

Late output uses the original tool address while that tool remains resident.
The inline fold reads the current in-memory bytes and parses new output on
demand. A standalone output document pins an in-memory revision so a
replacement cannot mix bytes between pages. Closing the resident session
releases these bytes. Saved tool folds can still show structured changes.


For indexed history, the initialize and resume responses return current
session state before the editor requests its transcript document. The owner
builds its live reconciliation state independently of that response.

Settled exchange headings read the committed outcome and scalar measurements
from the exchange summary. The session preview and the reopened transcript use
the same heading renderer, fold rules, and token visibility preference.
An exchange without a summary still appears in saved history. Its heading uses
committed opening and activity facts, and its outcome reflects interruption
after owner loss or cancellation when Stop was recorded.

A compaction row keeps the timestamp and local identity assigned at its first
observation. The session owner merges progress against its resident observation
and commits the addressed row before publishing it. Saved history retains
the last committed observation after owner loss.
The collapsed row leaves its generated summary in the content stream. Expanding
the row reads its first byte range. Further demand continues from the loaded
offset and renders the accumulated Markdown with its earlier context.

Task notices keep their timestamp and session-local identity. A terminal disposition updates the notice by that key or retires it. Rollback retires notices at the opening timestamp of the first removed exchange. Live updates and reopened history share notice identities. If a loaded notice is retired, the owner removes that identity in a document revision.

A `plan_complete` acknowledgement records a request, not a completed
implementation. The implementation report and completion row belong to the
exchange that commits the result. When the report is present, the completion row
anchors after it in both the live transcript and reopened history. If the final
source comparison refuses completion, the accepted revision stays active and an
eligible successor carries the refusal reason.

Both live and saved report headings open PlanReview. The action uses the owning
exchange ID to resolve the session's visible report notice and its immutable
object. Opening a saved report requires no event replay.

Assistant prose streams from the resident message. A completed item saves its
full body once. A successful turn completion can supply the boundary for a
message that is still streaming. If the final write fails, the owner restores
the resident item and leaves the previous transcript revision available.
Reasoning summaries update the owning status row.

The indexed document reads a byte window from the saved body on its owning
row. Long prompts and messages keep their block identities across pages. A
long opening prompt owns its own fold and can load independently of activity.


A steering interrupt appends a turn to the original exchange. After collecting
the native interrupt, the owner applies pending submissions in command order
before building the replacement. This lets steers submitted during collection
join the same request with their attachments. Queued follow-ups keep their
place for a later exchange. The replacement's admitted input names the
original steers by logical ID. The same transaction that accepts the matching
provider start confirms the saved steer rows, including when the adapter
omits an opening prompt echo. Reopening keeps those rows under their original
exchange and turn. A fork reads the version captured at its source turn.

The live owner holds any editable draft returned after failure. A retry sends
a new attempt under explicit user authority. After a host restart, the user
can recall authored text and paths to make a new submission.

Each conversation exchange has an opening prompt, a Thinking section and a
single output slot. While Main is running, the newest visible assistant prose
wins in transcript order, even when an earlier message was classified as an
answer. The saved summary supplies the completed response on reload. Without
one, a canceled exchange has no output in the slot.

When assistant prose starts or the provider classifies it as an answer, Harness
captures the IDs of tool checks whose complete result has yet to reach the exchange. The message
keeps its native role. The timeline and session history present it as commentary
if any of those results are missing before the message in transcript order.
This also handles a provider that streams its reply before Harness records
acceptance of the turn's prompt. A provisional response keeps subsequent
steering in the same conversation section.

Harness also records whether the parent was waiting for a delegated result
when prose began or received its response classification. The message keeps
the native classification for replay. Its display role stays commentary even
after the child report arrives, including on history reads. A subsequent
answer can occupy the response slot once all required results have arrived.

An exchange remains open while required questions, assigned children, or
check deliveries hold work. A ready result received between turns can start
a continuation in that exchange while other work remains. When the last
continuation ends, the owner rechecks those obligations and closes the exchange
once they settle. An ordinary queued prompt waits for that boundary before
opening its own exchange. A partial check result leaves the complete delivery
outstanding. An explicit Stop retires pending delivery and preserves collected
check evidence.

Provider compaction tied to a native turn appears in that exchange's Thinking
section, even if the notification arrives after the turn settles.
When an interrupt ends an in-turn compaction before confirmation, Forge
records the cancellation and omits the unconfirmed row from the transcript.
A later completion for the same compaction can still make the original row
visible.

A steer consumed within a native turn keeps that turn's exchange, including
when the provider reads it after an answer. The provider echo places the input
at its saved source position. A deferred prompt admitted as a new opening gets
its own exchange and turn. The renderer, exchange list, and session inspection
use that stored exchange identity. Late tool results update the original
exchange and turn. Unconfirmed steering remains visible under its owning
exchange until the owner settles its marker.

In indexed history, the tool opening records its original commentary and group position. Later native metadata, lifecycle, and output events keep that same owner, including callbacks from a certified background tool after its turn settles. Each output event records the selected stream and its committed extent. Range reads use that extent and stream from one database snapshot.

`/undo` uses the durable exchange boundary and records `exchange.rolled_back_at_ms`
so forks created earlier still retain and display those exchanges. `/fork-at` reads
the selected turn's saved native boundary. The provider copies its conversation
through that turn, and the fork's saved transcript shows the completed ancestral
exchanges through that turn before the fork's own exchanges, stripping
session-local actions on inherited rows.

The Thinking and Thought headings show elapsed time, tools and usage. The
root exchange owns the net **Edits** result before **Checkpoint** and **Checks**.
Its [reconstructed patch](checkpoints.md#change-attribution) advances at file
commit boundaries. A commentary's nested Edits group still counts operations.
A root exchange with reported plan draft changes also shows **Edits · plan files**.
Live publication records the latest plan edit revision. Saved history discovers
the fold from tool and callback path records and loads their patches on expansion.
The fold preserves successive patches and displays paths relative to the plan directory.
Clock refresh borrows the active section's clock and indexed running tools.
It reads occupied tool time from the retained heading facts
and redraws a Tools group only while one of its calls runs.
When root collection pauses the clock, the timeline updates the existing
entry's clock and cleanup state by address. The transcript refreshes its
heading in place when the paused clock leaves the fold layout unchanged.

A live exchange heading owns a fold only when its activity includes another
block. The current commentary can sit outside Thinking with all its tools.
In that case the heading may wrap, but the continuation rows belong to the
label. A duration or usage refresh can remove those rows without changing
the activity tree.

An exchange owns an ordered `ExchangeEntry` list of commentary, steering, responses, and typed event references. Commentary owns its tool records, reported file changes, completed check runs, instruction and skill reads, and steers. `ExchangeLayout::new` exposes unconfirmed input below the settled heading because it has no confirmed position in the provider's activity. A confirmed steer starts a new tool group. Live and saved commentary folds extend through the last owned activity, even when a read or steer ends the group. A question or new commentary starts a separate branch. The projection emits one "Considering initial steps" heading for activity before the first commentary and omits groups whose visible activity is empty.

The transcript omits assistant responses whose message state is `Interrupted`, while durable history retains their text and outcome. `Exchange::displays_node` applies this rule to live rendering and reopened documents. Each exchange indexes a reference to its latest eligible response. The reference can point to a streaming message as soon as visible text arrives. Earlier answers appear as commentary, and ordinary check continuations retain the previous response until a newer one qualifies. Committing a restart clears the selected response and retires answers through the replaced turn. Completed answers from those turns remain in the activity fold. The restart-pause writer records that retirement with the saved messages, and closing the exchange writes the current selection to the summary. When the selected answer changes, the timeline updates both messages' placement. Codex abandons a draft it was streaming when a steer arrives and never records it in the conversation, so that draft ends `Interrupted` and leaves the transcript when the steer is delivered, not when the turn settles: Codex reports the steer as a new `userMessage` item and stops streaming the draft without completing it, so `CodexNormalization::abandon_streaming_drafts` finishes every open agent message of that turn as `Interrupted` on the steer's `item/started` and ignores late deltas for those items; Claude Code finishes the draft before it reads the steer, so the draft stays as commentary. The rule reads the message's role, so the role must be settled when the turn ends: Codex and Copilot carry the phase from the item's start, and Claude Code and ACP, which classify late, mark the last pending prose as the response at every turn end, interrupted or not ([Messages](providers.md#messages)). A turn the host settles receives no such event. Stop uses the provider's native interrupt and commits the exchange as `Cancelled` when it settles. Failure finalization settles turns whose terminal event cleanup dropped, and recovery settles the turns of a host that exited. `Turn::finish` therefore applies the adapters' rule to prose still streaming without a role when it settles a running turn: the last such message becomes the response, earlier ones become commentary, and all of them end `Interrupted`. Prose the adapter completed or classified keeps what the adapter reported, and the adapter's own late classification of the same message is an accepted replay. Before this rule the interrupted reply of a stopped Claude Code or Antigravity turn kept no role and stayed under the `Cancelled` heading, cut off mid-word, while Codex and Copilot replies left the transcript. Interrupted commentary and reasoning stay in the transcript.

Thinking defaults to closed. The live output appears after Checks.
`ExchangeLayout` splits the running root at the latest visible assistant message.
The live portion includes the activity that follows it up to a separate branch,
including trailing reads and steers beyond the last tool group. These rows
nest under commentary and remain siblings after a standalone response.
The same builder uses the original node identities inside and outside Thinking.
Tools and Edits default to closed. Neovim cycles the progress dot between white
and gray on the shared render loop. The next message replaces the entire live
portion as soon as it has visible text.

The Tools heading reads `Tools · successful/total`, followed by a parenthesized denied count when nonzero, then elapsed time. Only successfully completed calls enter the numerator; running, denied, cancelled, interrupted, and failed calls remain in the total. Opening the group shows individual tool headings; opening a tool reveals its output. This includes the synthetic "Considering initial steps" commentary. Commentary settles and folds when its activity is no longer live, and live expansion overrides clear at that transition. A Tools group is folded whether live or settled, so `NodeMap::register` keeps a reader's choice to open it when it settles; clearing it refolded a group opened just before its calls finished. The Thought heading's `successful/total tools · (N denied) · duration` and the group heading share `tool_tally_label` and count through `ToolCounter::of`, so they cannot disagree. Each tool row's duration column shows milliseconds below one second (`92ms`), as the headings do, and completed whole seconds up to one minute. From one minute, elapsed labels show completed tenths of minutes, hours, or days (150 seconds reads as `2.5m`). A call that never executed, including every denied call, shows `—` on every provider, and its group and heading durations leave it out, because a provider that announces a call before its approval would otherwise report the wait as execution. A tool row that did not succeed shows one outcome line, preferring the host's own decision: `Failed: timed out after …` for a tool deadline, the approval's actor and reason for a denial (`Denied by Harness policy: …`, `Rejected by user: …`), `Cancelled by you; the turn stopped.` for a call whose approval the user cancelled, and `Interrupted before it finished.` for a call stopped mid-run. `ToolOutputView` carries that line and the row's marker state, so opening a tool after it ended renders them without re-projecting the entry. In an Edits group, a change refused by policy counts as denied, not unsuccessful. The final response stays outside the fold. Liveness requires a running execution clock, not merely an unfinished exchange: `Exchange::content` settles the newest group once the exchange parks, finalizes, or pauses for restart. A stop is the exception: its collection pauses the clock as well, but the newest group stays live while `Exchange::collection` is set, because the stop changes the rows in place and the exchange settles moments later; folding the group at the stop's first frame moved every row below it. Lifecycle metadata remains independent of the heading text.

Tool groups omit an explicit failed count; the successful/total ratio and optional denied count summarize outcomes. Their duration is the union of execution intervals on a shared clock. An announced tool contributes to the count but not to elapsed execution until its start is observed, so it cannot temporarily erase the group's existing duration. `Edits` headings count reported edit operations, and folded `Checks` headings retain latest result counts, total runs, and durations. Each tool row's marker comes from the call's typed `ToolState`, which `ToolHeading::of` carries from the retained call to `decorate_tool_heading`: green for a completed or running call, red for a failed one, orange for a denied one, and gray (`ForgeHarnessToolInterrupted`) for a cancelled or interrupted one. The heading once carried only failed and denied flags, so a call stopped by an interruption or a restart rendered as a success beneath a heading that counted it as unsuccessful. Denied calls, including approval timeouts, use orange markers without changing their retained `Denied` lifecycle. Expanding a denied tool shows its host approval reason instead of output, falling back to the provider diagnostic when no matching host decision exists.

The indexed store records a foreground watchdog expiry as `tool_timed_out`
under the tool's original turn and item in the failure settlement transaction.
Tool expansion reads that event and the matching approval decision and shows
any expiry notice beside the call.

An exchange heading's `N files changed` counts the distinct workspace paths touched by successful edits. `forge_exchange::change::workspace_paths` excludes the plan authoring trees in the current Harness state directory. Writing a design or proposed files there leaves the workspace count unchanged.

The parent Thought shows agent assignments, skills, and instructions at their original positions. Consecutive visible entries of each kind share a closed fold when there are two or more. The individual rows keep their agent or file targets. Automatic child reports reach the provider without adding user rows. A managed child's own activity stays in its transcript.

The top-level **Agents** fold starts closed as soon as a child finishes. The reader's expansion choice survives later completions and settlement. Enter on a result opens the child transcript. Each direct agent contributes its latest assignment once. At settlement the broker captures outcomes, the wall-clock span, summed tool counts and duration, token usage, and distinct workspace paths from resident children. The close transaction saves these measurements in `exchange_summary`. The collapsed view derives its heading and expansion target from those columns. Older summaries and exchanges without children have null outcome counts, so the reader uses the indexed child lookup to decide whether to show a plain Agents heading. Expansion resolves the individual assignments.

Until an exchange the user stopped settles (`Exchange::cancellation_requested` is set, or the exchange is finalizing as `Cancelled`), the root leaves out the children that ended `Cancelled` at or after the start of the exchange's latest turn, the turn the stop collects: the stop cancels the running children while the status area still lists them, and the status split closes only when the exchange settles. A child that finished before that turn started, including one a restart for a configuration change cancelled, keeps its row, and so does every child that ended any other way. A restart collects the turn and its children too (`Exchange::collection` is set), but the exchange runs on, so the root draws the children it cancelled at once. Withholding every cancelled child during any collection blanked the root while a restart collected and brought it back afterwards, and a stop after a restart removed the rows of the children the restart had cancelled and shortened the heading's span; within one exchange the root only gains rows. Drawing each child as it settled made the root appear with one child and grow while the status split shrank; drawing them once all had settled still inserted the root a frame before the split closed, so the rows above moved twice. The cancelled children now join the root in the publication that settles the exchange and closes the status.

Skill-read and instruction-read events remain siblings of commentary. `TranscriptRenderer::heading_marker` places their `≡` icon in the shared marker column, so their rows align with commentary while tool groups remain nested beneath their owning commentary. Instruction rows display paths relative to the working directory when possible, home-relative paths with `~` next, and absolute paths otherwise; the file-navigation action retains the full source path. Lua opens absolute source paths directly and resolves workspace-relative source actions against the session workspace. Enter opens the instruction file in a tab, and `,` in that file returns to the timeline path captured when it opened. Their persisted `ExchangeNode::InstructionRead` identity includes the original turn and full path, so files with equal names remain distinct and repeated observations of one path in a turn render once. Read groups and wrapped read labels keep the `≡` marker in both fold states. The node and fold metadata control expansion independently of the icon. Disposable state version 64 adds the normalized instruction-read event and timeline node; persistent settings remain outside the version namespace.

Live status uses the configured check name for exact-case runs and the same progress formatter as a full suite. It shows build progress first, then the runner's finished/total counts, without listing the requested case IDs. The IDs remain available in check details. `append_checks` puts progress and failure details on the command heading. A file selector reserves a child bullet from the start and fits its path to the view with the same formatter as PlanReview. The bullet does not appear or disappear as the command changes state. A heading wider than the window still wraps.

File writes in one activity section share a `Changed N files` node that composes reported hunks into an original-to-final diff from the recorded changes. Copilot reports a created file with one added row per newline-separated segment of its content, so `forge-provider-copilot/src/file_change.rs` drops the empty final row that follows the content's last newline. Failed and interrupted edits keep their diagnostic. Commands, formatters, and generators stay ordinary tools because checkpoint comparison attributes their filesystem effects.

Expanding a captured diff borrows its source and model handles before preparing
an independent candidate outside the presentation lock. The transcript owner
checks the source and request again at commit, nests each prepared body below
its heading, and publishes the affected ranges with their rebased fold endpoints
in one canonical edit. The loaded projection refreshes those branches using its
existing expansion and page choices. Later layout refreshes can reuse the
canonical body at the same nesting depth.

Running file-change metadata can refresh the operation placeholder by its
tool address. Appended provider output stays with that call while its running
placeholder remains visible. Stored terminal diagnostics use the ordinary
tool output view. A successful completion replaces that placeholder with its diff
when the host can verify that the current Thought's Edits group ends with
that operation and any earlier siblings are completed diff trees. The host
updates the owning follow-up's timing contribution, its enclosing fold
anchors, and the new
diff targets while preserving the current expansion choices. Layout changes
and compound updates use the broader projection path.

### Suggestion previews

A final message that is no longer streaming can show a suggestion preview. The
live projection decides this, because only it knows the message state. It
resolves the target only when the message's exchange prompt contains exactly
one linked fence, and it reads the prompt that the reply answered. A reply
whose prompt has no such fence, or has more than one, keeps the `suggestion`
fence as ordinary code. `markdown_block` calls `forge_diff::view::suggestion`
after Markdown rendering. The presenter compares the captured excerpt with
the replacement in place. File and hunk folds share the message's generation
and have separate choices. The section projection translates decorations,
gutters and targets together when hiding child rows. The activation target
routes to `TranscriptAction::Suggestion` with the original edit. A malformed, reversed,
out-of-range, or repeated fence shows as code with a one-line reason.

The reply owns its comparison cursor. A partial preview advertises a section
at the file fold with the current page count. A load request checks the
parent generation and replaces the owning Markdown block, including the
translated positions of any prose following the fence. The nested folds
keep their own expansion choices.

`ExcerptCache.suggestion` keeps each projected preview by block, so a
reprojection after a resize or fold reapplies it without recomputing the
target. Every path that installs a projected entry merges the entry's
suggestion map into the open presentation's cache, alongside fence context
and math.

Reopened saved history rebuilds the target from saved text.
`replace_indexed_entry` calls `record_indexed_suggestions`, which pairs each
saved response body with the fully loaded prompt body of the same exchange. It
uses only bodies that hydration already read, so it adds no turn or event
reads. A prompt body with unloaded content produces no target, and its reply
stays plain until the prompt loads.

Activating a preview emits `TranscriptAction::Suggestion`. The
`open_timeline_entry` handler routes it to `forge.shared.suggestion.confirm_apply`
with the session workspace. That call asks for confirmation and verifies the
captured lines against the live buffer before replacing anything.

## Node state and paging

Diff context presses use the revisioned diff input path. Each press checks
the owning node generation and published interval before preparation and
again at publication. Indexed folds retain the counts revealed at each end
while releasing the comparison bytes. Only matching saved evidence restores
those counts. Unverified patches keep their original rows.

The host lays out generated Markdown as physical buffer rows and publishes
styles, actions, and authored byte maps with those rows. Link labels and wrapped
table cells each have a visible byte range.
The host retains Markdown link destinations as transcript actions and projects
their label ranges separately from surrounding prose. The editor applies the
link highlight over inline syntax, then routes explicit activation to the
browser for web URLs or to the current editor window for source locations.
The editor resolves relative source links against the session workspace and
normalizes a slash-prefixed drive path on Windows. It reads line anchors from
`#L` suffixes and recognizes `:line` on an absolute destination when the full
name is unavailable and the path before the suffix is readable.
Before editing the linked file, the link handler saves the origin window's view.
When that window returns to the origin buffer, the handler restores the view
alongside Neovim's jump-list navigation.
Link targets include the destination in their identity, so a refresh does not
block activation of the same link or redirect it to a replacement destination.
The Markdown renderer also reads a
`language path#Lfirst-Llast` fence header and assigns a single target to the block.
Both endpoints are required, one-based, and inclusive.
The transcript routes that target through the same link action and keeps the
code's language highlighting across the activation range. The header, omission
markers, and unverified rows go to the excerpt's starting line. Verified rows
resolve the captured cursor column after subtracting transcript and Markdown
padding, so activation lands on the corresponding source character.
Rust displays the path and line range as the header of a linked fence. Neovim
draws the filetype icon before the path as inline virtual text. Ordinary fenced
headers show the language with its icon after it. The icon adds no buffer bytes.
Code uses the surrounding document background.
Opening or synchronizing a live document schedules one Rust worker per open
presentation. The worker captures pending syntax under the presentation lock,
releases it for analysis and publishes accepted results through the usual
document change notification. A replacement presentation invalidates the
worker. Background previews still request highlighting through the editor.
The presentation reuses language captures for identical fenced source across
layout changes. Completed linked fences also enter the asynchronous syntax queue.
The host matches the excerpt against the indicated workspace file and uses
the Tree-sitter outline to find the smallest containing declaration. It returns
declaration rows with source highlights and line destinations. The open presentation
retains results by message and exact closed fence. Streaming fragments register
their owning message. The fence's first displayed row belongs to the current
layout, so settlement can reuse the context when the fragment joins the full
message. The host inserts physical rows inside the Markdown fence before layout.
Neovim includes them in selections and keeps their syntax highlighting.
Stored messages and provider history retain the authored excerpt.

`NodeMap` owns the expansion choices, node incarnations, and output sources for one open presentation. `NodeState` travels inside block metadata, so one publication changes text, node state, and visible ranges together. Lua sends `set_expansion`, `load_more`, and `retry_loading` actions with a view sequence and node generation, and every window showing the presentation shares the choice. A newer action supersedes an older one in flight, and a superseded answer does not synchronize the replica, so `set_section` sends nothing when the same transition is already in flight for that node generation. An editor that repeated the expansion before each answer arrived once kept the section collapsed although the host had opened it, until an unrelated session read happened to synchronize the transcript.

The timeline has no aggregate byte, row, or block limit. Only individual deliveries are bounded: tool output arrives in 16 KiB source chunks with an initial 64 KiB formatted prefix, and expanded bodies load two window heights at a time in 64 KiB pages, with at most eight section requests per viewport pass. A failed section reports once and waits for an explicit retry.

`ToolOutputView` keeps the ANSI parser across deltas, and `ToolOutputSnapshot` shares output storage with separate output windows without copying or reparsing. `BufferText` shares immutable packed rows through `Arc`. Fenced code is published first and highlighted later by `TranscriptSyntax` jobs, each with a 10-second deadline, so highlighting cannot delay text.

Each native item keeps its checked identity and original thread/turn ownership through reload. `ItemStart` fixes the item family. `ReasoningKind::Full` and `Summary` stay distinct in durable history and never become commentary. Assistant prose preserves explicit unclassified, commentary, or response interpretation. An open transcript updates the block of unclassified prose on every delta exactly as it does for classified prose, because an adapter such as Claude Code or ACP classifies a message only when a later event or the end of the turn settles its role. Reasoning has no transcript block, so a reasoning delta changes the transcript only through the status row's own `Replace` operation and never re-projects the session. A `MessageCompletion` replaces accumulated deltas; an interrupted snapshot keeps its `Interrupted` state in durable history and never becomes a final answer, and an interrupted response leaves the transcript under the rule in [Exchange content](#exchange-content). Positive native user-message items retain their sender treatment and any matched submission association, so attachment references stay in the existing registry rather than copied into event payloads.

A configuration change during a turn interrupts that turn and restarts the request as a new turn in the same exchange. The interrupted turn's partial response leaves the transcript like any interrupted response, while its commentary and tool activity stay. The timeline keeps that activity without drawing a restart marker. A native echo of a Forge submission keeps its turn evidence but gets no transcript node, because the broker already rendered the admitted prompt, and the internal resume, rollback, and continuation submissions never appear as user rows. Task starts and task continuations render through `ProjectionBuilder::task_notice` as one notice block whose Harness-authored provider input sits in a closed fold, because the user's own words are the start title or continuation reason and the instruction text only explains what the provider received. A continuation once rendered its input as a separate unfolded block, which filled the transcript with plan JSON and resume instructions on every phase hand-off. Providers that echo such input without a submission identity are recognized by the exchange prompt the echo repeats, so the echo adds no second copy.

Approval-timeout continuations keep their original request reason, target details, complete command sources, and associated tool arguments in the notice body. The coordinator retains every expired request until consumption; admission persists this human-facing body separately from the provider's unchanged continuation guidance, including task continuations.

A committed conversation rollback publishes `interaction_rolled_back` together
with the `document_changed` patch that removes the rolled-back exchanges. Task
and compaction notices owned by those exchanges leave with them. The rollback
records no `Goal cleared` row when it removes a goal whose start it rolled back.

Indexed history supplies the same session compaction boundary to rollback review
and rewind admission. For each session-owned compaction, the store reads its
latest lifecycle state and uses the original start or introduction time. Only
completed and unconfirmed compactions can invalidate an earlier native
checkpoint. This lookup leaves compaction summaries unread.

Tool descriptor refinements update the same item without changing its family. Final descriptor and output snapshots replace prior content only when supplied. Output appends and replacements remain distinct, and repeated final snapshots must agree. Display identities use structured turn/item addresses; late output and verification links cannot be rebound through a concatenated key or the newest turn.

The tool store shares one descriptor between the original start evidence and
the current execution until the provider changes its fields. The store and live
projection share retained completion evidence. Reported file operations share
their payload with the display projection while replay still compares values
against the original evidence.

Provider-native child events keep their original binding and turn scope
through transport. Forge renders the delegating invocation's own work in
its transcript. An independent child transcript and an Agents result come
from a Harness-managed assignment, which has its own saved exchange.

Each committed host callback's file diff appears as **Host file changes** after activity and before results. Its identity includes the original scope's exchange and a digest of that scope and exact host call ID. The view remains independent from native file-change snapshots, including when the host effect arrives before the matching native transcript item.

File headings inside the activity **Edits** group display paths in the owning
session's editable plan workspace relative to `<session>`. Live tool rows and
saved diff expansion use the same label rule. Fold identities, file actions,
and raw patches use the original paths.

The transcript status column already reserves two cells for its guide.
`forge_session_view::diff_view::nest_branch` subtracts those cells before
adding the heading's indentation to the file, hunk and source rows.
`materialize_diff` then reserves space for the gutter and moves source
ranges with the text, preserving the diff's own indentation on wrapped lines.

## Check results

The indexed transcript renders the confirmed final reply outside the Thought
fold. The live projection and the saved summary resolve the same check
dependencies before choosing the reply's display role.

Internal check-result deliveries retain receipt and replay evidence but have no standalone transcript row or status section. The Checks categories show their outcomes. Rust schedules delivery directly from its internal inbox; Lua does not schedule delivery.

Replies produced while exchange-owned check results are outstanding stay inside the exchange's Thought fold as commentary. The exchange stays open through those checks and their deliveries. Its final reply appears outside the fold after the provider receives the last result. On reopen, the indexed reader uses saved message dependencies and delivery positions to keep the same boundary. User replies and question answers still establish their own response boundaries. [Exchange completion](project-checks.md#exchange-completion)

On restore, a steering confirmation needs an admitted prompt stream to produce a user row. A host-generated input can carry a native steering confirmation without a prompt stream. Checks appear in Checks, child reports in Agents, question replies with their questions, and task transitions in their notices.

During a run, `TimelineStream::update_checks` updates status. It removes status atomically when publishing the result. The Checks root groups executions by Format, Lint, Type checking, Tests, Builds, and Custom. Run headings align outcome, elapsed time, per-definition number, name, and diagnostic counts across categories.

Each run owns its Output and any Diagnostics fold. Severity folds appear only for reported diagnostics. The diagnostic rows link to their source locations. Builds also retain artifacts. Each test run owns its log, runner failure, and case groups. Case groups compress single-child ancestry from adapter metadata without merging different case IDs. The renderer puts failed and incomplete cases first and folds passed and skipped cases by default.

Check logs load from the session owner's live capture on expansion and display at most 100 lines. The renderer formats and highlights JSON or JSONL using the format declared by the adapter. Activating the heading or a preview line opens the full live log in an output document. Check details also expose the separate stdout, stderr, and combined captures. Historical runs show their structured results.

The root and category summaries count distinct definition IDs using each definition's latest executed command state, independently of selection paths and case rows. Case totals use the latest reported outcome for each definition-and-case identity. Missing and unfinished cases remain visible in their run but do not replace earlier outcomes in the summary. Runs count every executed command, including prerequisites and failed executions, while pending and skipped commands count as no execution. The supervisor reads an optional generic JSON report from callbacks and never parses runner output itself.

`CheckSupervisor` holds admission and records under one lock, and the active run owns the source-work permit until its processes are collected. Process cancellation runs in an independent task, so blocked output cannot delay termination. `CheckPublication` coalesces intermediate snapshots in a separate persistence worker and flushes the terminal snapshot before the result returns. Automatic repair continues the owning exchange through a dedicated transition that keeps its prompt, usage, and checkpoint.

## Status

`SessionPhase` projects exactly one visible phase, and `buffer/status.rs`
combines it with optional `CheckActivity`. Rust renders the first readable
sentence or standalone heading of the newest reasoning summary and publishes
its `thought` byte range and inline styles. Lua appends the root thought
after the primary phase and local key hints, separated by `│`, and clips it
to the remaining columns. The timeline uses the footer thought highlight
across each preview. Rust derives elapsed labels from its own start timestamp.

`CheckActivity` captures every selected command in execution order, including queued and terminal states, from the existing run records. The renderer reconstructs this activity for presentation. The check tree shows structured progress and latest output for running commands, the result for successful commands, and the reported cause for unsuccessful commands. Completed timestamps freeze command durations. During preparation between commands, the timeline retains the preceding tree for the same run until its successor starts. The renderer adds the completed count to the primary status heading. It uses `Working` and the run clock when checks are the only activity, including task verification. Check commands are direct children of the primary row in every phase. Lua appends pending questions as sibling branches and preserves the connecting stems.

`TimelineEntry::Status.agents` lists every unfinished managed child exchange as a `StatusAgent`. `timeline::running_agents` builds the list from the timeline's `AgentLifecycle` entries in delegation order, once per child exchange. It runs at the observation snapshot and after every `TimelineStream::update_live` replacement. A reasoning message updates the existing status row of the owning child. A single active child gets one compact row. Multiple children share headings by profile, model, and speed. The Rust renderer aligns elapsed times, agent numbers, and tool counts in two columns with a four-cell gutter. It clips each thought separately, hides previews as space runs out, then uses one column if both fixed portions cannot fit. Lua applies the shared thought highlight and animates each spinner independently. Check rows shorten the filter before dropping it or shortening the target and output. Error and warning icons carry nonzero counts.

Test preparation keeps the current phase message on the same row as its phase, such as `Building · Built forge-diff`. A known test inventory does not replace the Building label before execution starts. Once cases run, the status displays finished and failed test counts, even for a single selected case. Check results retain individual case identities and output.

Formatting progress appears only when the adapter reports a known file total or at least one file outcome. Without that evidence, the running check's row keeps its title and elapsed time without a zero-count detail.

The check supervisor projects all active runs in start order, followed by
requests still in the exchange owner's admission queue. Starting a run
replaces its queued row by identity in the same publication. A completed run
leaves live status and contributes its result to the timeline. The status
heading counts the selected checks in both groups, and each running row uses
its own elapsed clock. Existing session shortcuts still target the oldest
active run.

Check status and `check_status` share the latest-message selector. It removes terminal escapes and skips diagnostic borders, source gutters, and annotation rows, so a closing error frame cannot replace the preceding message. The live capture keeps the complete output.

`WorkflowActivity` builds lifecycle text from `LifecycleAction`. Started enters a task or phase, Continued starts another automatic exchange, and Resumed restarts paused or interrupted work. The status row's `BlockMetadata.status` carries its row, animation flag, hint context, and a `handoff` flag, and Lua reads these from committed metadata, never from label text. `handoff` is set while the phase is the predicted hand-off (`WorkflowActivity::HandingOff`, rendered as `Working`), and `Reveal:publish` adopts a settlement that arrives with it as seen instead of revealing it, because the queued successor replaces that exchange at the tail a few owner steps later. Rust marks each running check's icon with a `ForgeTimelineStatusSpinner` decoration after wrapping. Lua maps those byte positions through its indentation and question branches, then registers the visible marks with `forge.infra.render_loop`. The Braille phase spinner advances every 64 ms. Check-tree markers and the `/mcp` loading indicator share the `◐`, `◓`, `◑`, `◒` sequence at 128 ms per frame. Both frames use the same clock sample. A status view with only circular markers subscribes at 128 ms. The view skips unchanged glyphs, redraws marks when their positions change and releases the subscription when the window closes or is suspended. Animation leaves buffer text unchanged. The picker polls its catalog independently every 2176 ms. Rust renders elapsed labels and refreshes them only inside a sync, and a silent tool or held provider response emits no host events. Each clock that a running label formats starts at its own instant, so `SessionPresentation::sync` measures `LabelDue`, the earliest instant at which any label shows its next whole second, refreshes the labels once that instant has passed, and returns the remaining delay as `activity_due_in_ms` (also on open). `StatusView:schedule_refresh` keeps one timer for that delay and requests a sync when it fires. Two independent one-second gates, the host's and a poll on the spinner tick, once sampled the clock every 1.04 to 1.08 seconds and skipped a displayed second whenever the drift crossed a boundary; the measured deadline changes each label within a timer tick of its boundary and never skips one. A sync with nothing due returns an empty patch. Neovim draws no window while Command-line mode reads a line, so a status, transcript, or picker countdown changed by a timer or a host event stayed frozen while the user sat at a `:` prompt. `forge.infra.command_line_redraw.request` flushes the pending screen updates once per main-loop turn while the editor is in Command-line mode; `forge.buffer.apply_async` calls it after each applied publication, `StatusView` after each render and spinner frame, and the picker after each countdown tick.

The exchange owner reconciles the native timeline and status document from the same committed cancellation snapshot before publishing its state notification and document wake. Settlement must update that document even after retraction removes the provisional exchange; otherwise Lua can report an idle session while the native status document still renders cancellation in progress.

A finished exchange alone resolves to `SessionPhase::Idle`, and the owner claims the next queued message a few steps later. Publishing that idle phase closed the status split and reopened it at every hand-off, so `BrokerObserver::hand_off_phase` substitutes `Working` with no running clock, which `buffer/status.rs::primary_text` renders as `Working` without a duration because the successor publishes the first clock (a `Working · 0s` row followed the finished turn's clock, then jumped to the successor's), while `task_successor_pending` or `successor_turn_pending` (`input/readiness.rs`) holds. Task state owns the pending entry or continuation. At exchange close the owner can start the task's next exchange directly from that state. `task_successor_pending` reports task work whose source exchange completed and whose admission gates allow it to run. Required questions, answers awaiting delivery, pending approvals, unresolved delivery, and collecting checks can hold that work. An eligible task reads as a hand-off and runs before a queued follow-up. Check rows use each invocation's recorded selector and adapter progress. Case selectors display their count while full IDs remain in run details. `successor_turn_pending` is true for a user message already claimed for its own turn, or for the message `select_pending_input` would offer next when `TurnOfferGates::admit` passes; the owner's `InputOffer` handler applies the same gates, so the prediction and the offer cannot disagree. The same substitute replaces `AwaitingPlanReview` when the acceptance of the revision in review is already decided, either recorded on the plan (`SessionCommand::recorded_acceptance`) or waiting as a `plan_acceptance:` terminal request of the current task: an automatic acceptance with a saved comment first sends the comment back for revision, and the revision it then accepts reaches review only for the instant before execution starts, which showed `plan · review` and a review status between the revision and the execution. The editor's winbar keeps `plan · draft` through a hand-off (`activity.turn_awaited`, which counts a compaction only when its `turn_waiting` says a turn follows it). Both status resolvers, `HarnessBroker::live_interaction_status` and `BrokerObserver::build`, apply the substitution last, after the cancellation and pause overrides. A suspended queue, a reserved or failed message, a queued follow-up held for checks, a pending approval, an owner whose activity is `Unavailable`, and unreadable admission state each leave the phase idle, because the owner would start no turn and the row would never clear. A local directive is excluded for the same reason. A `/compact` the owner has accepted but whose attempt has not started also reads as the hand-off, because the work it waits for settles to idle first: the idle phase between the preceding work and its own `Compacting` phase closed the status split for a frame. `ExchangeDriver::compaction_wait_publish` records that wait on `BrokerObserver::compaction_waiting` after it starts a command and after every wake, counting the active compaction until its attempt starts and any compaction still queued, and re-projects the status through `owner_refresh_idle_status` whenever the record changes, so the hand-off also ends when the command fails before its attempt. A committed input command can add or withdraw the predicted message without any exchange event, as an edit reservation that lands between a settled turn and the next claim does, so the owner's `finish_input` re-projects the status through `HarnessBroker::owner_refresh_idle_status` before it completes the command. An interrupt between a finished turn and its reserved work withdraws the prediction the same way: it pauses the task with no exchange to stop, and nothing else republishes the status, so `owner_cancel_local` re-projects it through `owner_refresh_idle_status` once the pause commits.

## Usage and durations

The native-ready clock pause updates the existing exchange clock before finalization.
The transcript refreshes its cached heading when the pause leaves fold state intact.
Follow-up sections and live folds still use the entry projection when the clock stops.

Completion stops the exchange clock before finalization and publishes the stopped clock before host effects and the final checkpoint run. The presentation renders running elapsed labels from its last snapshot and the broker's clock so a pause that stayed unpublished until the exchange settled let the heading count on through the checkpoint and settle lower, as `Thinking 5s` followed by `Thought 4s`. `HarnessBroker::present_clock_stop` measures the pause and installs the paused snapshot under the presentation lock, so every label refresh comes either before the pause instant or after the paused snapshot, and `complete_foreground_native` delivers that snapshot as an observation publication that host effects wait to drain. The label refresh follows the clock, not redraws: `presentation.lua`'s `owner.sync` adopts the status and schedules the next refresh from `activity_due_in_ms` as soon as a sync result arrives, before the transcript patch applies. Chained behind the patch, the refresh waited on every resize, which keeps the transcript re-rendering, and the timer stood still until the resizing stopped.

Explicit Stop finishes the exchange clock and commits its terminal heading
before resource collection completes. The session status follows the
committed exchange and task. Internal reconfiguration and rollback can
park an exchange with `ExchangeCollection::Pending` or `Settling` while they
collect resources. The reader is never shown that interval, so no label names
it: `SessionPhase::Stopping` carries `cancelled`, taken from
`Exchange::cancellation_requested`, and the status row reads `Stopped` for a
cancelled turn and `Working` for a turn stopped to run again, while the
exchange heading reads `Cancelled` or `Thinking`. A cancelled exchange that is
saving its result reads `Stopped` and `Cancelled` as well. Only a collection
past its deadline, `ExchangeCollection::TimedOut`, has a label of its own.
`Exchange::resume` and final settlement clear the collection.

Usage reports carry independently available input, cache read, reasoning, and
output counts. The report ID deduplicates replay, and a model call ID
correlates token and timing reports from the same call. The active exchange
updates its accounting in memory, including corrections to earlier turns
when an intervening cumulative snapshot arrives. At settlement, the writer
saves the accepted report versions and the affected turn totals. Saved
usage views read the counts and completeness stored on individual turns.
An addressed late correction may read the saved reports to rebuild its
accounting.

The next root exchange inherits each provider thread's latest cumulative total
from its owner. A provider can repeat the previous call's breakdown under an
unchanged total when the next turn starts. An uncorrelated repeat equal to the
inherited baseline charges nothing. A changed total keeps the current call's breakdown
when the provider reports it, because the native thread may have been replaced.
An exchange without a newer total passes its baseline forward. Forge saves the
baseline at exchange admission and loads the last retained counters when the
owner attaches or the conversation rewinds.

The heading's output count and speed cover the turns that reported output.
When a turn has an unknown count, the heading uses the turns after the last
unknown count for both output and throughput. The input count still covers
the whole exchange. Speed requires a known duration for the same turns.
`Thread.ContextUsage` updates context occupancy separately from token spending.

The outer display duration covers active execution and freezes during user-input and permission waits. `Exchange::observe_blocker` treats a `question:<id>` blocker as it treats an `approval:<id>` one: the first such wait pauses the clock and the last to end resumes it if it was running. `HarnessBroker::handle_foreground_question_change` records one for every pending question of the exchange that a waiting tool or the turn's stop depends on, so the model's turn, still open while `question_ask` waits, no longer counts the user's answer time, and the status reads `Waiting for your answer`. `SessionPhase::resolve_status` derives that phase from `ExchangeActivity::AwaitingInput` even though the paused clock and the question controller leave the exchange's own question fields empty; before it did, the phase fell through every working branch to idle, so the status split showed only the question list. Tool time is the union of overlapping calls on that host clock. Native model time instead uses reported call duration or complete positively observed native call endpoints. The ledger does not replace missing call timing with host elapsed time, tool subtraction, or provider collection latency; missing timing keeps native throughput unavailable. A report counts as a model call only when it carries a call identity, a duration, both endpoints, or a changed token total. A lone endpoint with none of these cannot be attributed, as with Copilot's call-end event; counting it as an untimed call erased the duration of the call it ends and removed the throughput figure from the heading. A `TurnUsageReport` with endpoints preserves them without synthesizing its `reported_duration_ms` field. Each `ToolCall` retains its first observed execution start and terminal timestamps, and a call first seen at completion shows `—`. It also records `Exchange::tool_instant` readings at those two points. That clock is the exchange's active clock while the exchange runs, so a tool waiting for approval or input pauses with the Working timer; Codex reports a command's execution start before it requests approval, and wall-clock tool time therefore counted the whole wait. After settlement the reading continues in wall time from the frozen duration, so a background command keeps counting. Host-generated tools and records without active readings use wall time.

An exchange interrupted by host loss reports a lower bound on that duration. `ExchangeMetrics::observed_elapsed_ms` holds the active-clock reading at the last recorded exchange event, and `SqliteStore::interrupt_detached_execution` settles the clock at that reading, because recovery cannot tell execution after the event from the interval in which no host ran. A turn that was silent, or paused at an approval, when the host stopped therefore shows less than its wall-clock time, and the offline interval is never added.

TPS uses estimated model-active time. The host tracks turn start and tool waits on a monotonic clock. Output from the same turn invalidates guessed waits for tools that are still running. The exchange merges model-active spans from its own normally completed turns and saves the union duration and corresponding output count with its summary. The Health picker reads saved turn durations to compare median TPS across its existing model groups. Tool execution time measures its own interval union, including background runs. A settled exchange with an unavailable duration omits TPS.

The terminal turn transaction also saves nullable `native_model_active_ms` using the same turn clock and native wait intervals. The exchange summary merges these alternate active intervals over the same measured, normally completed turns. If any of those turns lacks native intervals, the summary value is `NULL`. Health uses saved turn rows for its Native tab. The exchange heading uses the shared estimate.

Tool-group headings also show the union of their calls' execution intervals, excluding idle gaps and counting overlap once. The group uses active-clock readings when every call has them, otherwise wall-clock readings for the whole group so its intervals share one clock. Missing execution endpoints leave the group duration unavailable. Individual rows still show each call's own duration.

The exchange metrics header shows input summed across every request in the exchange, followed by the cached share of that input as `(N% cached)`. The input total is token expenditure, not context occupancy, and the winbar reports occupancy.

The saved `show_token_usage` preference controls the token section of Thinking
and Thought headings, including throughput. Session presentation resolves it
when the session opens and reprojects open history when its configuration changes.
Live clock refreshes use the same preference. Usage collection continues with
the section hidden.

The saved `show_context_growth` preference, which defaults to off, adds
`{before} → {after}` after the token section and before the trailing file
tally. `HeadingDisplay` carries both preferences through live and saved heading
projection. The live renderer reads context before the first started turn
and after the last started turn. Saved headings read `context_before` and
`context_after` from the `exchange_summary` row, so
reopening history reads nothing from `session_event`. The section is omitted
unless both values are known, and compacted tokens never appear in it.

## Transcript window and pickers

`ExchangeOpening::User` and `InputIntent::User` carry `UserInputContent`.
The broker resolves each structured reply against its submitted question revision
before persisting it, retaining the original wording, choices, selected or freeform
value, and reply identity. A user opening renders before the Thought fold; a reply
delivered during existing work keeps its chronological position. Admission selects
that position independently of provider delivery, so a required-question continuation
keeps its original exchange even when the provider starts another turn.

Rust owns transcript rendering; Lua uses `exchange_opening.notice` only to identify
task notices for composer actions. Task notices and plan execution rows (`Plan complete`, `Plan failed`, and phase rows) are drawn through `TranscriptProjection::event_row`, whose heading keeps the whole title visible when its fold is closed. A task notice whose exchange settled `Complete` or `Cancelled` with no output and no error draws only its notice row (`ExchangeRecord::is_settled_output_free_task_notice`): a goal paused before its first turn and later resumed otherwise left an empty `Thought` heading beneath `Goal started`. One shared question-group renderer produces the blue **Answered N questions** fold. `question::project` places each controller question's row after the `question_ask` call that asked it, which `Exchange::question_call_positions` finds: the n-th question operation of an exchange belongs to its n-th successful `question_ask` call, and a row whose call is not found goes to the end. The row once always went to the end, after the response the answer led to.
`QuestionHistory` merges consecutive answered groups under the same parent regardless
of submission batching or delivery through a waiting tool. Intervening visible activity,
pending questions, withdrawals, and exchange boundaries end the run. Each branch retains
its original question action. Canonical question projection checks question and reply
message identities before adding an occurrence, so an admitted answer has one transcript
owner and a later correction remains distinct.

Provider acceptance carries the typed turn into the broker. Delivery through
steering preserves the content category. Answers render on acceptance while
consumption tracking remains independent. The host uses the input's question
purpose to show pending or failed replies in their own status section. Input
identity links the pending row and the admitted answer.

The Harness controller binds a transcript from `forge-session-view`, a status document from Harness, and a composer buffer owned by Lua. The status document has its own revision, so status-only updates leave transcript rows unchanged. `HarnessStatusView` owns the split above the composer and a separate display buffer, so local notices never modify the native replica. The transcript retains blank space below its tail when content shrinks. Its replica enables `preserve_topline`, which anchors the top row by source identity independently of cursor movement during a fold.

Main and child timelines share one transcript buffer, so a native jump mark cannot restore the previous timeline. When a child link switches timelines, the presentation records the outgoing timeline in its navigation history at the same commit that saves the outgoing view. Returning selects that timeline again, which also retargets the composer, and restores its saved view. Switching timelines through the picker starts a new navigation chain.

Switching a saved session into the current tab releases both window-bound presentations before transferring the panes. Their buffers, drafts, and queued input remain session-owned. The receiving session then binds fresh presentation, composer-height, and scroll observers to its new windows; closing only the old tab does not release those subscriptions.

`views/harness/workspace.lua` pins the transcript and composer with `winfixbuf`
and blocks commands that would close an individual pane or unload its buffer.
When `:tabclose` closes the tab, the workspace releases the pane locks and
presentation after both windows close. The session and its buffers stay
available for reopening.

Neovim's `:windo`, `:bufdo`, and related list commands split a pinned window whose previous window is also pinned, and they leave that unowned split focused. Netrw runs `:windo` from a non-nested VimEnter handler, which suppresses WinNew, so opening Harness from a startup command otherwise leaves a second composer window as the current window. Approval and input routing then target the wrong window. The lock therefore sweeps the Harness tab at SafeState, after every command and handler has returned. It closes any unowned split that still displays a Harness buffer and returns focus to the owned pane. `:new` and `:split {file}` have replaced their copied buffer by then, so they keep their windows.

Composer height follows wrapped rows within the configured bounds, and `smoothscroll` lets tall drafts scroll within one physical line. If the whole draft fits, the viewport starts at the first line, which stops Insert-mode scrolling from hiding the top of a short draft.

The status split preserves the transcript's position when resizing. `StatusView:resize` measures the composed text in screen rows, reserves at least two rows even while idle, and bounds its height by the available window space and 16 rows. A spinner line that fits by itself sits on the second row. The split pins its viewport to the earliest row that keeps the phase indicator visible, accounting for wrapped input rows above it. The same sizing rule applies during cancellation, so the split shrinks as child rows disappear. Unloading the status buffer releases its window and observers. The separate status-details view retains the complete content and supports normal scrolling.

Full observation refreshes select the running exchange before a finalizing or newest exchange, matching live status updates. A newer queued exchange therefore cannot temporarily clear Working or the active question wait. The gray `Questions` heading is a local fallback for pending questions when no host phase row exists.

The composer clears on submission. The transcript first shows the prompt when the host admits it into an exchange. `TranscriptRenderer::prompt` supplies the prompt's gutter marker, indentation, and text highlight from the first draw, while the provider can still be starting. The exchange projection supplies the separator when the transcript already has rows.

Prompt blocks retain the submitted lines, including inline attachment labels.
The message renderer measures a one-row preview across nonblank lines and
keeps the fold boundary in source coordinates. Only the closed projection
joins the lines. Measurement and projection use the same sequence of prompt
parts. Each fenced block contributes a filename, language or generic code tag,
and consecutive quoted lines contribute one quote tag. Expansion uses the
original block, including its whitespace.

For responses, `forge-transcript` selects signed rows from the parsed Markdown
code blocks. The host measures them against the same three display lines as
an ordinary preview. The closed projection maps the selected rows back to
their authored bytes. Expansion uses the full block. Saved projections make
the same selection within the response prefix already loaded for the page.

The shared system prompt describes illustrative and linked diff fences for
main chat. Review threads skip that guidance.
Populated `diff` and `diff:language` fences use DiffView's change captures
and intraline matcher. Typed fences send the source on each side to the
Markdown syntax worker. Illustrative fences render exclusively from authored text.

A closed empty diff fence with a repository-relative path and an explicit
revision requests a comparison. Final response publication resolves the local
revision names on the repository read pool and records the commit IDs with the
owning message. The syntax worker reads that mapping for the addressed settled
answer and compares the file's blobs at those commits. It selects complete
hunks on the new side outside the presentation lock. The owner validates the
message before inserting literal rows. The stored answer retains its authored
text. Linked rows carry no mutation targets.

When an opening prompt expands, the message projection also sends its folded
row as `prompt_preview`. Live and saved transcript windows use `sticky_prompt`
to pin the opening below the winbar. After scrolling or publication, the
window resolves the first visible block's `transcript_exchange` through the
replica and looks up that exchange's `:prompt` block. A collapsed prompt
already has the display row in the buffer. This lookup needs no host request
or history scan. A non-focusable float covers the first text row without
moving the viewport or adding text to the replica. It yields to the active
cursor and selections and closes when the opening is visible or the window
leaves the transcript. The host resolves `show_sticky_prompt` from the
session and global display settings, defaulting to true. A settings
publication refreshes each visible header even if the viewport stays still.

The host builds pending rows from admitted submit commands and the committed
input snapshot. Explicit follow-ups go under “Queued follow-up inputs”. A
prompt directed at the active invocation goes under “Steering active turn”.
An automatic prompt that can open immediately appears with its exchange.
`StatusDocument` places pending rows above the phase block. The editor can
refresh this document while the driver is busy applying earlier commands.

A receipt can reach the input queue before the broker projects the exchange.
The queue continues to supply accepted user steers during that interval.
Staging starts a 64 ms display delay when it first sees each user steer.
It retains the deadline and submission order by input ID across ownership
changes. The document reports the earlier of the next deadline and the next
elapsed label change through `activity_due_in_ms`. A flush reveals due rows
even when the queue has not changed. Consumption before the deadline skips
status entirely. Failures, question replies and queued follow-ups appear
immediately. Interrupt
selection includes the receipt, but an accepted receipt alone cannot authorize
a restart. The executing owner rechecks the exchange for unread steering.

When an exchange takes ownership of a pending steer, its original input ID
still supplies the status row. `Exchange::pending_status_inputs` keeps a user
steer there while the exchange is open and the provider has yet to confirm
consumption. This covers the gap after Ctrl-I when the interrupted invocation
can no longer echo and the replacement has yet to start.

Pending steers appear in status in submission order. On consumption, the
exchange places the prompt at the provider's reported position, under its
preceding commentary when that commentary owns the activity. The native
anchor never renders.
If the exchange settles without consumption evidence, the transcript shows the
message as unconfirmed. During Ctrl-C collection, an echo correlated with the
stopped invocation confirms that same transcript row and excludes the steer
from the returned drafts. Rust reports interrupt availability with the document.
Steers already claimed by a replacement stay visible in status while the
replacement starts. The hint reflects steers still available to claim.

Lua validates each status snapshot in a hidden buffer. The split keeps its
previous rows and interrupt hint through transcript preparation, including
when the first steer arrives. After preparing the first patch or snapshot,
the editor commits the remaining patches, status, hint and split geometry
without yielding before revealing the response. Status-only updates publish
as soon as their snapshot is ready.
If either document fails to apply, the editor requests both snapshots by
opening the same document and view again. The host reuses the live owner.

A failed input may still require recovery after the transcript displays its text. The status keeps its recovery notice and the transcript keeps the prompt. The retry key opens recovery choices for unconfirmed input and can discard the queue entry without repeating the message.

`HarnessResponseReveal` observes the live top-level exchange's committed node lifecycle. When late input resumes an older exchange, the reveal follows the end of that exchange and retains its bounds through settlement.
After transcript and status publication, a new transcript
revision in a live exchange follows that exchange's output when the owning composer window is
focused, including tool activity before any response text. Following scrolls only when the tail
overflows the available rows. Folding content or removing status rows leaves the top row in place.
A permission review or
other floating popup whose previous window is the composer counts as composer focus,
because the user who was following the stream did not move to the transcript; a
popup entered from the transcript leaves the reader's position alone. Focus is checked at
publication, and unchanged revisions do not replay navigation. Each commit
already includes the physical height of tables and completed formula output.
Focused transcripts restore the cursor, viewport, and both Visual endpoints
through the shared buffer position resolver.
A PlanReview acceptance or revision request is an explicit submission, so on success
it returns focus to the composer and positions the transcript at its tail, exactly as a
composer submission does. Closing PlanReview without a decision restores the previous
window and position.
A newly settled exchange reveals its response only when focus is outside the transcript. Each visible window measures from the exchange's prompt through the tail in screen rows, including wrapping and the winbar. Completion explicitly reveals the result: an exchange that fits aligns to the bottom even after its progress collapsed. A taller exchange places its prompt at the top, exposing the beginning rather than the end of the response. When steering was consumed mid-exchange, the newest steering row replaces the original prompt as that anchor, so the reveal starts at the reply to the steering instead of the earlier answer. `HarnessResponseReveal` recognizes such rows by their `ForgeHarnessPrompt` marker. An unconfirmed steering row keeps prompt styling through its decoration, but `TranscriptRenderer::unconfirmed_prompt` gives its marker the `ForgeHarnessUnconfirmedPrompt` capture, which links to the prompt highlight, so no reply is presented as answering input the provider never reported reading. Folded responses retain their positions. Initial adoption and timeline switches establish a baseline without replaying navigation, and skipped reveals are consumed rather than deferred. The one exception is an exchange that settles while no window of the current tab page shows the transcript: a hidden tab still synchronizes, so `HarnessResponseReveal` records the exchange as `deferred`, and `owner.hasten_displayed_refresh`, which runs on `TabEnter`, publishes it again once the transcript is displayed, under the same focus rule.

The host publishes readable formula source while optional conversion is
pending. When converted rows are available for the current document, the
host publishes the replacement text and associated byte ranges together.

Each transcript shares one physical buffer. Its owning window supplies the
display width for table layout. Other windows wrap ordinary prose using
their own width. A width-owner change or resize can reflow the table in every
window showing the document. Before the native commit, the editor captures
each window's cursor and top row and the active Visual anchor. The shared
position resolver maps those positions back from authored byte offsets after
the commit and clamps them when their original text is no longer visible.

Table borders, cell continuations, and text occupy real buffer rows.
Characterwise yanks whose endpoints lie in the same wrapped cell use that
cell's mapped segments and the whitespace removed by wrapping. Selections
across cells and linewise or blockwise yanks use Neovim's operator behavior.
Scrolling loaded transcript content uses native buffer rows. Neovim still
soft-wraps prose, and the transcript window's list indentation aligns
continuations with the item text.
The status column draws a guide on continuation rows of top-level
entries, including soft wraps and collapsed previews. It follows the projected
node ancestry through a section's visible children, so their own indented
markers stay in place. Wrapped table rows and borders draw the guide from their
owning block. Virtual transcript padding carries no guide.
The host identifies the exchange that owns each block.
The editor uses those boundaries and the window's wrap height to curve a guide
only when it is the exchange's last gutter symbol. A later fold marker or an
adjacent session event with a gutter marker prevents the curve. Prompt
guides reuse the prompt marker's color. The saved visibility setting defaults
to on and redraws the gutter without reprojecting the transcript.

A tab label stores no session name. `views/harness/tabline.lua` resolves each tab at render time to the Harness view whose transcript window lies in that tab and shows that view's transcript buffer, then prints that view's session name, truncated to 16 characters, or `ai:[new]` while unnamed. `/sessions` can move a view's windows to another tab, a background view can receive a rename, and a session can be deleted. A copied label went stale after each of these events, so the derived label changes at the next redraw instead. `controller.refresh_winbar`, session deletion, and history clearing call `tabline.refresh`.

When a tab has no Harness transcript, the tabline checks the focused window underneath any popup. The GitHub field editor resolves both the document and its metadata sidebar to the same title. Issue and PR labels use `i:` and `pr:` with the same 16-character limit after the prefix as `ai:`. Other windows use the buffer name. Forge restores the user's tabline when the last Harness or GitHub document view disappears.

Only the transcript window owns the winbar. A trailing `*` marks a model, thinking, or speed change waiting for current work to stop. Configured defaults and requested overrides remain separate from a turn's confirmed model. The turn starts with no confirmed identity and updates it only on `Turn.ModelResolved`; absent native confirmation stays unavailable. The host translates that original turn's metadata into editor notifications without exposing native provider events to Lua.

The global statusline follows the explicitly active session, including while
its timeline is closed. During the root session's working phase, lualine draws
a dot beside the model indicator. Its existing refresh cycle samples the same
white-to-gray pulse as the timeline's live commentary marker.

`views/picker/` owns every compact Harness decision surface: one state and layout model, a renderer, and a float anchored to the bottom of the transcript and composer. Structured rows use stable field IDs. The picker hides the terminal cursor through a paired global `guicursor` transition and restores it afterward. Window-local highlighting cannot hide a focused terminal cursor, so keep this transition. Because `guicursor` and Insert mode are both global, the picker shows the cursor again when the user leaves its tab, and when its tab is entered with the picker focused it leaves Insert mode and hides the cursor: otherwise returning from a composer that was typing put the picker into Insert mode, and its hotkeys edited the unmodifiable list and raised E21.

The `/sessions` Activity column reads each loaded session's working phase from
`session.harness_by_id`. It adds the current execution interval to the accumulated
duration and excludes predicted hand-offs. The shared render loop updates the
highlight of each visible `◉` in the next column using the timeline commentary
pulse. Phase and whole-second changes redraw the options without requesting
another preview. When work returns to idle, the picker reads `session.list` again
for the latest exchange closure. That timestamp or the session creation time
determines the order even while the clock runs.

`/sessions` previews saved history in a read-only float without taking a session lease. The host projects the full collapsed history at the transcript width through the same summary and section renderers that open the live timeline. The snapshot retains block identities, fold metadata, highlights, and exchange boundaries. Lua applies it through the shared buffer renderer and attaches the live transcript's window presentation, so the same gutter draws the guides.

The preview float runs from the first transcript text row beneath the winbar
to the picker’s top border. A blank bottom border provides one row of space
after the latest exchange. The window uses a zero `scrolloff` for tail
positioning, and virtual rows above a short transcript keep its tail aligned
to the same spot. The original transcript keeps its window, buffer, and scroll
position. If another selection arrives during snapshot preparation, the
preview only applies the latest selection.

`/undo` and `/fork-at` share transcript preview behavior. Both lists follow
transcript order and navigation stops at either end. `/undo` lists local exchanges
and presents rollback scopes on confirmation. `/fork-at` includes inherited
and local finished exchanges with a provider turn. It selects the newest one with a usable
final checkpoint. Confirmation sends the exchange and its final turn to
`session.fork`. The presentation resolves the opening by block identity, marks
its first row, and uses the picker's uncovered height when scrolling and
clamping the window. It opens folded top-level responses in that exchange
through the normal section expansion request. The picker retains focus, and
closing it clears the mark and restores the prior transcript position.

`session_navigation.lua` keeps a closed or displaced view's buffers in `state_by_session_id` so a later resume restores its transcript and draft.

Shift-Enter in `/sessions` closes the picker and resumes the chosen session in its own tab. Session navigation focuses an existing view or creates a tab for the destination. If the user moves to another tab before the reply, navigation restores that window and the selected Harness session after creating the destination.

On a successful `session.active.stop` or `session.active.terminate` reply,
session navigation closes the retired owner's presentation locally, since the
host already closed its documents. It closes the session's tab and keeps its composer buffer for a later resume.
When that tab is the editor's last one, navigation removes the Harness panes
and leaves the editor open.

Choosing another session in the current tab (`/sessions`) must draw the target once. Swapping buffers into the visible panes and opening the target's presentation there drew each intermediate state: the session being left without its decorations once its presentation closed, the target at its first row, then at its last. `switch_in_place` instead opens the target, a retained view or a new one with its own buffers, in a hidden float over the transcript window (`layout.open_hidden_transcript`), bound to no composer. The source keeps its panes, presentation, and selection while the target's presentation commits its native rows and positions itself there. `HarnessPresentation.when_rendered` then calls `complete_switch`, which in one callback releases the source's presentation, gives the composer window the target's composer buffer, converts the float into the transcript split and closes the source's transcript window (`layout.place_transcript`), binds the target's presentation to the composer (`bind_composer`), and closes the session picker through `on_settled`. The picker and its preview therefore stay on screen until the target replaces them. A switch can finish while the user works in another tab, as a provider switch started in one tab does when the user moves on before the host answers. Placing a buffer in any window runs that buffer's `BufEnter` autocommands even when focus never reaches the window, and each view's activation autocommand selects its session, so `place_in_background` suppresses that selection whenever `complete_switch`, or `activate` without focus, places buffers into a tab the user is not in. Without it every later submit and `:ForgeHarness` in the user's tab acted on the other tab's session: a submit read that session's empty composer and did nothing, and `:ForgeHarness` focused the other tab. Whether the user is in the source's tab comes from `session.selected_harness()`, the view the user last selected, never from `session.harness`: `forge.client` delivers every reply to a session request with that session's view active, and the target's transcript usually opens, and so completes the switch, inside such a reply. Reading `session.harness` there treated the target as the user's selection, placed it behind the tab the user was looking at, and left the source selected, so the first submit typed into the new composer went to the session being left. For the same reason `controller.with_state` and the client's reply scope keep a selection made inside their scope instead of restoring the view that was active before it. The session left behind stays retained with its buffers and draft. A target that a newer switch supersedes, or whose view is deleted first, is abandoned with its float; a target whose transcript fails to open is still shown, with the failure its presentation reports. A session displayed in another tab moves into the current tab the same way, and its former tab closes. A hidden transcript window belongs to no tab, so `valid_view` and the tabline ignore it. Deleting a session calls `session_navigation.session_deleted`, which finds every view of that session through both registries and the buffer map, stops its event subscription and presentation, closes its tab, and wipes its buffers. The host reports a deleted session's document reads as `session_not_found`, which `presentation.lua` treats as terminal, so a view left open stops reading and shows that the session no longer exists.
