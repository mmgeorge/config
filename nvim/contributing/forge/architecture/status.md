# Status view and index writes

Staging the wrong hunk, or discarding an edit the user made a moment ago, loses work that Git cannot recover. Forge therefore keeps semantic records in Rust, gives every write a precondition checked at execution, and queues writes through one journal per worktree. Lua never derives an action path from displayed text.

[Git repositories](git-repositories.md) covers repository reads and observation, and [Buffers and rendering](buffers-and-rendering.md) covers publication.

## Status documents

Status and GitHub PR Head share the commit summary formatter in `forge-diff-view`. Each reference keeps its complete object ID for actions alongside the display chunks. Status aligns the branch columns across Head, Merge and Push.

Status reads issue numbers and the branch prefix from `.forge.json`. An issue edit replaces only the `issues` property in the captured syntax tree, preserving other tools' settings and the source of legacy check definitions. The Git writer compares the saved file with the captured bytes before replacing it.

`forge-git-status` owns section selection, diff demand, refresh and mutation
admission. The host opens standalone source and saved diff documents through
`forge-source-view`. Each service tracks its own document admissions, revisions
and pending deliveries. Closing a standalone document leaves Status open.

The shared semantic projection interleaves source rows and declaration folds.
It uses the raw diff to place deleted declarations relative to surviving ones,
while keeping removed rows in their original coordinates for actions. A row
inside a fold keeps its own raw edit identity regardless of
where it is displayed. Whole-hunk headers belong to the Full presentation.

Both services read repository versions through `forge_git::content::acquire_source`,
use `forge-diff-view` for projections and report `forge_buffer::delivery::BodyState`.
A missing side supplies empty canonical bytes. An unavailable source carries a
diagnostic, while a failed read propagates the underlying error. A highlighting
failure still allows the service to deliver source text.

`StatusDocument` publishes `StatusSnapshot` values holding a document revision, view kind, repository context, ordered sections, and semantic file records. A file record carries a numeric handle, source generation, section, change kind, display path, rename origin, and statistics state, but no rendered rows or diff bodies. `forge.status_render` shows paths relative to the editor cwd captured at open, and owns every header row.

`forge.views.commands.open` gives the primary Status view its own tab and focuses
an existing non-floating Status window when one already displays the document.
`forge.status.show` mounts the document in that window. The invoking window keeps
its buffer and pin, so picker teardown cannot remove the Status mount. A failed
initial load closes its new tab only while it still contains the untouched opening
buffer in its sole window.

Status and branch comparisons share the discussion anchor mapper, not the
thread collection. Status scopes threads to a worktree and its HEAD. A branch
comparison adds the checkout identity and the selected reference or commit.
The path filter limits where a thread appears, not its storage scope.
Standalone commit comparisons use a separate commit scope. Their anchors refer
to immutable diff rows and do not provide a working-file target for suggestions.

The editor sends new prompts and replies to the active Harness session. Each
thread stores its own ordered input and exchange references, so replies can
come from different sessions. Archiving a thread leaves those sessions and
other threads intact. Expanded cards observe their own entries, and open
documents that share a scope receive confirmed thread updates.

Worktree comparisons keep Viewed marks in `forge-branch-review` under the
worktree's Git directory, outside the index and Harness history. Each base and
checkout pair has a separate file. A partial mark saves the intermediate text
between the base and saved file so Status can show the viewed and unviewed hunks
as two ordinary file entries. Refresh restores a mark only when the file's
saved content identity and mode match the saved values. A branch restore is
separate from a review mark. It addresses the captured comparison and modifies
only the working file. Lua checks selected paths for unsaved
buffers before opening the confirmation and before sending the write. Rust
rejects historical comparisons and stale saved content. Git checks out the
selected paths through a temporary index and never publishes it to the real index.
Live branch comparisons subscribe to the same worktree watcher as Status.
For an unstaged LFS file, the comparison identifies the saved payload by its Git pointer blob. Forge can therefore persist a whole-file Viewed mark without staging the payload, and a later content change returns the file to Unviewed.

When Status opens from a saved file, Lua captures the worktree line and its
screen row before switching tabs. Rust resolves the path in the Status
inventory and loads bounded diff bodies only for that path. An unstaged edit
takes priority. For a surviving worktree line, Rust translates through
unstaged edits before looking for a staged row in index coordinates. Lua
applies the body before opening the enclosing folds and aligning the cursor
to the captured screen row. A missing match leaves the cursor and folds alone.
If the receiving view changes during the lookup, Lua can still install a
valid body delivery but does not apply the navigation.

Status keeps the visible expanded diff readable while `views/status/replacement.lua`
requests its new generation. It checks the document, generation and body

revision before admitting the replacement. A new publication samples every
window after preparation, so moving to another file while waiting changes the
position it preserves. Collapsed file moves need only the file records.

For the first inventory, Lua writes every file heading as actual buffer text.
It prepares context, history and section endpoints with the ordinary fold
renderer. The remaining collapsed files each contribute one row, without a
placeholder body. Their row indexes keep contiguous one-line runs of at most
64 entries and materialize the relevant subtree when a file is addressed.
The first redraw therefore supports native search and expansion anywhere in
the list. File highlights are computed when displayed.

Lua prepares the candidate in scheduled slices. Closing the view, changing its
text, or publishing a newer inventory prevents a late candidate from overwriting
it. The final buffer write and cursor restoration run together on the editor thread.

Expanding a file sends its handle through `StatusInput`. Rust acquires the source lazily and returns `BodyDelivery`, with a first body snapshot followed by patches under the body's own document identity. Initial demand gets the two verified sources, parses them, and requests a declaration comparison when their syntax handles support it. A parse failure returns a line diff with a diagnostic. After comparing, the service checks the repository generation for freshly read and prepared sources. Projected index sources keep their own admission path.

Status, BranchDiff and BranchDiffFile defer line counts on open and refresh. Lua displays the paths first and requests counts in pages of 100 file headers. It prioritizes the cursor's page and starts prefetching another page when its first displayed header is within 100 buffer lines ahead. A jump skips intervening pages. Only one count request runs per view document, and its completion checks the file generation before painting a suffix. Count delivery does not rewrite the buffer, advance the document revision, or create a body. While building the folds, Lua records each file's last body or placeholder block and resolves fold ends directly from that index.

Marking a whole file Viewed or Unviewed moves its existing handle between sections. The host sends the changed heading and section edits, not a document snapshot. The editor retains the loaded body, folds and counts because the source generation stays the same. A partial mark changes the intermediate source, so the host reconciles the touched path instead.

Counts, filters and body reads select the same comparison sources. For whole files in either branch review section, the Git worker compares the base blob and saved working file. For a partial review it compares base to intermediate for Viewed and intermediate to working file for Unviewed. Stage or unstage alone does not change those endpoints.

The host formats the same highlighted suffix for count pages and complete file headings. Lua fits an on-demand heading using the actual count widths and overlays it on the buffer row, replacing the trailing marker on an untracked file. On selected Visual-line rows, Lua layers the selection highlight over the heading's path and counts during redraw. A resize reflows the file headings from the retained inventory. Neither operation needs a new Git read.

An unfiltered Status or BranchDiff open sends no file-matching requests.
The editor reads its Tree-sitter diff default from a display marker on open.
The document owns the active value in `diff_view.tree_sitter_diff`. A
`toggle_tree_sitter_diff` request updates linked comparisons through the
same publication transaction as visibility changes. It leaves the marker alone.
With a content filter active, Lua submits file handles and generations in
batches. Rust uses known line counts where they decide membership and otherwise
checks the selected source without publishing a body. Lua keeps exclusions only
for the current filter and revision. It holds pending expansions until the
result arrives and drops open requests for excluded files.

Full / All omits isolated, unchanged class method moves before grouping
Tree-sitter diff rows. The two raw hunks remain available for whole-file
actions and line matching. Omitted hunks split display groups so staging
an adjacent edit only selects its visible group.

Loading an editable file body delivers its header counts beside the body. This
does not advance the inventory revision or capture a repository-wide selection
history. The host replaces only action targets owned by the selected file. In
the ordinary folded buffer, Lua replaces the file region by identity and
repairs enclosing fold ends through their reverse index. A requested unfold
becomes visible in the same commit. A later fold toggle reuses the retained
file source. Views with mounted inline discussion cards still use their
annotation-aware document renderer.

Diff controls prepare replacement bodies before acquiring every linked view's
document lock. The owner validates each requested option, inventory revision,
source pair, and body revision before adopting the bodies and publishing the
per-view option deltas. A standalone source buffer applies its prepared blocks
directly as an atomic splice after rechecking admission.

Status and BranchDiff read **Hide rename references** when opening a document.
Lua omits `hide_rename_references` for the enabled default and sends `false`
when disabled. The `toggle_rename_references` action uses the diff control
queue for the current document and its linked comparisons. It leaves the
saved preference unchanged. Rust suppresses highlighting for confirmed
same-file references while retaining the original Git hunks for actions.

When staging publishes a predicted index before its syntax is ready, the immediate body can use the line matcher. The background syntax task computes the supported declaration comparison before adopting the new body and counts under the document lock. Adoption verifies the file generation and both source identities. A hunk keeps its identity when both matchers produce the same edit.

Count collection checks attributes before consulting its cache or reading sources. A `filter=lfs` path supplies the shared file heading's muted `lfs` suffix instead of counts. On expansion, the Git reader resolves local payloads, and the shared diff code groups display-only text into one review unit. Normal stage and unstage on that unit select the whole file. Git applies its own filters. Visual line writes and discard still reject LFS payloads. Binary previews use the shared byte-size summary regardless of storage.

Repository invalidation during content acquisition or cached-analysis validation leaves the body deferred, not failed. Its delivery requests another demand without publishing an error body, so Lua retains the pending expansion and retries while the file remains requested. An unchanged-source refresh preserves that retryable state. Non-transient read failures and unsupported sources remain terminal diagnostics rather than automatic retry loops.

Display grouping merges adjacent hunks whose scopes are equal or nested and whose padded windows are at most six lines apart. Each group keeps the union of its raw hunk identities, so actions on bridge context stage exactly those edits. The `expand_gap` request carries a body location and a gap ID, direction and remaining count. Status validates the body generation and sequence, then publishes the prepared file body. A control has no Git or discussion target. Visual selections skip the control, and expanding context leaves the raw edits unchanged.

## Call changes in Status and branch comparisons

When diff logging is enabled, the shared page loader supplies a numeric `timing` operation ID. The host scopes counters and timers to that request, forwards progress from the Rust worker and attaches measurements to the outgoing page after cache lookup. Cached expansions never replay previous measurements. See [debugging](../debugging.md) for the event names.

The interactive Status document requests a single comparison between HEAD and the working tree on first expansion. The working tree includes staged and unstaged edits and non-ignored untracked sources. The document owns the captured graph for its revision. A new revision replaces the graph on demand. Worktree previews and local file diffs do not register a Call changes section. Pull request review uses the same projection with a pinned pair of commits.

BranchDiff and BranchDiffFile retain the index stamp and rename pairs from comparison enumeration. Their first frame contains just the folded Call changes heading above the review sections. The first expansion captures the base tree and stage-zero index paths on the Git worker. The two read operations on `repository.status.document` use document identity and revision. `call_diff` takes an optional parent row handle and a continuation offset. `call_definition` accepts a published handle and returns the exact blob text and definition position. Source writes accept only ordinary Status locations. Lua checks both endpoints and the intervening rows before reducing a Visual selection to source targets.

The Status service shares a call graph across open documents with equal repository, checkout, base and index identities. A file filter scopes root discovery. Each document owns its tree, published handles and continuations. Closing a document or replacing the comparison cancels pending reads through the document's lifetime channel. An index change outside a single-file review still advances its revision because dependencies can change. Viewed marks and diff controls can advance the document revision while retaining the graph. The Git reader verifies checkout and index before delivery, and the editor checks document revision, request identity and fold state before showing a reply.

Status passes supported changed paths and captured sources to [language adapters](languages.md#declarations-and-coordinates) on blocking workers. Each adapter discovers and pairs definitions and finds incoming calls from its edits. Only changed files contribute nodes. A compiler may consult unchanged files for types. The host skips test files and unsupported languages.

Status maps returned definition positions to captured Git blobs, orders calls by source position and caches the graph across expansions. Root pages carry an optional `warning` when Cargo manifests or lockfiles differ. The editor displays it above the first row, independently of paginated diagnostics.

Each caller retains one edge per resolved definition. The host follows incoming edges from edited definitions to cache the paths that lead to changes. The first pass of iterative Kosaraju traversal starts only at edits and records incoming edges along the paths it visits. This keeps unchanged intermediaries while excluding unchanged callers above the edits. Each strongly connected component with no incoming edge from another visited component contributes its first changed definition in source order. Single-file comparisons consider only local paths for root selection. Expansion can still follow paths across changed files.

The presenter uses a blank sign for unchanged intermediaries and a tilde for edited definitions on surviving edges or at roots. Navigation uses captured definition coordinates, and an ancestor check stops recursive expansion.

A `?` before a method name marks a possible Rust trait implementation. Expand the trait method to see the candidates. When the declaration is outside the comparison, the candidates appear under the caller.

## Linked worktrees

The Status command handlers capture the context workspace and branch prefix
before requesting choices. `:ForgeWorktreeOpen` supplies the current window's
working directory to the same picker. `views/status/worktree.lua` checks for a
local WezTerm UI, opens the shared picker and passes the selected ref and object
ID through the branch prompt unchanged. The prompt previews the destination.
Only the branch name determines the relative path. Closing either prompt
before submission has no Git or terminal effect.

`worktree_picker.lua` opens from local revision data and fits the list within
the shared minimum height and a cap based on the tab's regular windows.
The float anchors to the bottom of the tab.
The invoking window retains command context.
The picker waits up to 100 ms for the asynchronous WezTerm pane list so a
quick reply groups checkouts before the first frame. A slower reply regroups
the visible rows using the same matching rules as launch and preserves the
selection by path. The picker requests PRs one at a
time through Status's lookup, cache and renderer and stops scheduling on close.
Independent pin and archive files under `stdpath("state")/forge/worktrees`
use a hash of the canonical path. Successful removal clears both markers.

`worktree_preview.lua` requests one Status snapshot at a time for the highlighted
checkout. The picker covers the origin with a non-focusable float immediately
and shows loading text only if the first snapshot still needs time after
100 ms. After delivery the preview
closes the host document and uses `status_render` with the row's PR presentation.
Status and Harness use the same winbar renderer. Status takes the help shortcut
from the installed document bindings, which also supply the full help popup.
The non-focusable worktree preview uses the renderer with only the Status title.
The picker keeps keyboard focus and owns the active mappings.
It keeps the last completed snapshot visible while preparing the next buffer,
then swaps buffers in the same float. It skips intermediate selections while a
read is pending. Empty results and picker disposal clear the preview.

The [Git backend](git-repositories.md#linked-checkouts) owns repository identity,
creation, copying, removal and verification. Lua matches the canonical root to trusted
`worktree.repositories` options. When `copy_paths` has entries, Lua requests
`worktree_copy` after creation and records its duration as `worktree.copy.complete`.
Only after copying succeeds or is skipped does Lua run optional setup with
`vim.system`. A copy retry resumes at the copy step.
The checkout's project settings may supply the ordinary branch prefix only.
A failed setup retains the checkout. Retry verifies it before rerunning setup,
and successful setup verifies it again before launch. Opening an existing
checkout goes straight from verification to launch.

`worktree_terminal.lua` runs `wezterm cli --no-auto-start` asynchronously.
It checks the invoking pane before creation and lists panes again at launch.
Forge matches reported pane directories against the checkout path. When a
pane omits its directory, Forge accepts an exact workspace name if no other
pane in that workspace reports a conflicting path. It recognizes editor
titles so it can activate an existing Neovim pane across sessions. It also
remembers the pane and process IDs of editors it started in this session.
When available, Nushell owns each new editor pane. Its `--execute` command
decodes the editor argument list, runs Neovim, then returns to the interactive
prompt on exit. Forge launches Neovim directly when Nushell is unavailable.
The new Neovim process confirms startup in a private temporary file, which
the caller removes on completion or timeout. A pending launch reserves its
checkout until confirmation. Only new workspaces receive the configured
tabs and splits. After startup and layout, Forge activates the editor pane
through the CLI, just as it does for a reused editor. On success it sends
`FORGE_WORKTREE` through Neovim's terminal UI with the pane ID and a random
token. The optional [WezTerm handler](../../../../wezterm/forge_worktree.lua)
consumes a one-use file under `~/.cache/wezterm/forge` matching the source pane,
destination pane and token before switching to the pane's actual workspace.
Forge removes unclaimed requests after five seconds. Without the handler,
the editor stays available for manual switching.

## Diff questions

Status routes the shared Harness effort commands to the session activated for
editor actions, not the last timeline viewed. The active-session statusline
shows the preview while Harness debounces and applies the selection.

Status captures the selected anchor when `A` opens the discussion composer.
Questions and edit requests share that composer. The active session receives
the authored prompt and source context with its current permissions. A later
reply can use another active session.

The review thread stores entries in submission order. Each entry names its
receiving session and input. The reader links the exchange ID after admission
and reads only the addressed exchange. A restored card starts collapsed.
Expansion starts an independent reader for each entry. Readers fill their
original slots even when results arrive out of order. Folding or retiring the
card stops the readers.

Live answers replace progress only for the matching exchange. If live status
names a different exchange, the reader checks the saved answer for its own
entry. When that read still shows an active exchange, the next status tick or
notification resumes observation without an immediate retry loop. Enter on
a message opens its stream in the receiving session.

Card rows carry no Git target. Source selections use the old and new line
coordinates from published diff anchors and keep selected text independently
of display gutters.

The discussion context adds a `Selected source:` linked fence after the diff
excerpt when every selected new-side row is contiguous in one live file. The
fence uses the rows' new-side text, which is the worktree for unstaged changes
and the index for staged ones. Removed-only rows, gaps across omitted context,
multiple files, and commit comparisons produce no fence, and the excerpt alone
carries the selection. Apply-time verification against the live buffer covers
any difference between the captured text and the buffer.

Cards render answers through `markdown.preview`. An answer that contains a
`suggestion` fence attaches a suggestion context holding that answer's prompt
and, when known, the discussion's opening context, so the host can resolve the
target and return a preview. When the first read already contains a suggestion,
the card requests its opening context before rendering the answer. Ask gets
that context from the original prompt. The linked fence supplies the preview language. The shared
diff renderer highlights the old and new hunk ranges with the same groups
as deletion and addition counts.
Suggestion file and hunk headings omit fold arrows like the surrounding Status diff.
The card draws its left border and line numbers as one sequence of virtual text.
Long diff lines wrap within the card after reserving the gutter. The card
passes each fragment's source byte range and remaining display cells to
the same row renderer that paints the surrounding diff. The row background
fills the continuation gutter and trailing cells up to the card's inner edge.
That padding stays virtual so copying and applying preserve the source.
The shared `W` selection reads the displayed
gutter from that row, including blank padding on continuations, and skips
the card border. Tab on a suggestion heading changes its nested fold while preserving
the parent discussion. Other card surfaces, such as pull request review,
pass no context. Pressing Enter on the heading or a preview row calls
`forge.shared.suggestion.confirm_apply` with the Status workspace, which asks
`Replace code and save?`. Status checks for unsaved changes before opening
the dialog and again on acceptance. A normal Neovim write triggers the
existing `BufWritePost` refresh. The suggestion fence heading and
diff rows take precedence over thread navigation and links. A partial suggestion keeps the complete edit. The card
requests another page near its last visible row and releases its preview
generation when invalidated. The preview stays available after a refused
apply.

Status scopes worktree discussions to the worktree and base commit. On
first send the host captures the entire reviewed side from the loaded file
generation. The private checkpoint repository retains one Git blob per
distinct content under `refs/forge/status/<id>`. Threads share identical
blobs and keep their original side and one-based range in the saved anchor.
Forge retains these objects indefinitely, including after a base change.

As bodies arrive, `views/status/discussion_anchor.lua` batches ranges by
snapshot, side and current file generation. The host returns the original
coordinates for identical bytes and diffs changed files against the opening
snapshot. Unique moves follow the text. Deleted ranges follow the next line
or the preceding line at EOF. An identical copy takes precedence when the
same path appears in both staged and unstaged sections.

Status caches source block IDs and offsets by body revision. Each paint maps
those addresses through the current folds. A fold can hide a card without
changing its attachment. Only changed files with complete bodies allow a
nearest-line fallback. Replacement preparation keeps the old view readable
while the host maps the new generation and loads pages through displayed
discussion ranges. A stale reply cannot update the current generation.
Failed comparisons can retry on a subsequent redraw.
A missing file or changed base hides the card until that comparison returns.
Older anchors use hunk fingerprints and available line numbers as hints.

## Refresh

The Status position policy resolves the destination and the screen anchor
separately. A surviving cursor line holds its screen position. For a deletion,
the preceding survivor holds its position while the successor moves into the
gap. A replacement receives the cursor at its first row. Visual and Select
endpoints map independently and clamp toward the surviving selection.

`views/status/row_map.lua` matches the old and new projected source runs
within an affected file. Unchanged source identities, unique edit fingerprints
and the unchanged side of an index edit partition the runs. A histogram diff
matches the remaining text without gutters or cards. These matches can move a
cursor only. Git uses the captured targets and threads use their opening snapshots.

The last painted cards retain their source row and message addresses until
the new projection commits. A progress row follows the same exchange into
its answer. A folded card uses its header. An archived card resolves to its
source, even if another card shares the attachment. If the source is gone,
the ordinary hunk and file fallback rules apply. Card-only updates translate
source blocks directly through the physical row mapping.

Cursor movement looks up file headings through the fold owner of each nearby block.
It does not scan every file fold for each row in the viewport. In the ordinary folded
view, the leading context and the trailing stash and history rows are independent
regions. A change to either region patches its source and visible rows without
reconstructing the file inventory. Views with inline comment cards retain their
source-aware publication path.

Push, pull and About publish their initial text, changed Git output or model, and
completion through the context renderer. Between those updates the shared
animation clock replaces only the spinner glyph with an overlay on the owning
row. This leaves the buffer text, sidebar projection and expanded diffs intact.
The next context publication clears the overlays before replacing the rows.

Open Status documents share a Rust filesystem watcher per worktree. Forge asks
the platform's `notify` backend to watch the worktree root recursively and adds
registrations for Git metadata and ignore files outside that tree. The backend
manages its native registrations. Forge applies Git ignore rules to incoming
events and preserves events for tracked paths. The last document to close
releases the watcher. Immutable comparisons have no subscription.

The host groups filesystem events into 150 ms batches. It checks Git ignore
rules and the index before publishing `status.changed` to affected documents.
If the backend reports dropped events or requests a rescan, the host requests
a refresh without relying on the reported paths. An initial notification covers
changes made while registration ran. Lua routes notifications through its
existing request queue and keeps one pending refresh during an active one.
Only refresh results advance the document. Returning to a ready Status buffer
reuses the loaded diff bodies and only flushes outstanding worktree changes.
Manual refresh remains available if the watcher fails.
Hidden Status and branch comparison tabs retain watcher notifications until they become visible. An explicit file expansion can read its displayed generation during a refresh without overtaking queued writes. The host trace records `status.refresh.phase` timings for the repository lock, writer reconciliation, and Git read.

An external refresh observes the whole inventory because Forge does not know which paths changed. A known write instead reconciles the staged and unstaged sides of its affected paths. Both send changed records, retired handles, and section edits. Adding one file to Staged sends its handle and insertion offset, not the other staged handles. The host still maintains a sorted vector, so an insertion can shift handles in memory without reading those files or serializing their rows.

The editor applies section edits against the base revision. It uses the row index to skip consecutive runs of unchanged files, including their loaded bodies. For example, removing the last unstaged file changes the physical position of every staged file but does not require text or metadata edits for any of them. A matching settlement advances the inventory revision and pending operations without rewriting buffer text.

Changing a source generation invalidates demand, counts, and body targets for that file. Read-only demand accepts an older inventory revision for a live handle, so unrelated updates cannot fail a visible read. An inventory revision gap requests a full snapshot. A body revision gap requests only that body. Refresh requests coalesce into one active and one pending refresh.

An on-demand worktree count retains the canonical blob ID on the host's file
model for the counted generation. Whole-file stage copies that count to the
predicted Staged heading when the source stamp still matches and the old index
matches HEAD. The prediction sends the new heading with its count. Settlement
keeps the count when the confirmed HEAD and index match the counted comparison.
If the write stages different bytes, the heading requests counts for the new
comparison. Counts are display data and never serve as a write precondition.
Unknown counts stay distinct from zero.

## Mutations

Normal stage and unstage validate the original target before resolving a
changed block's owning display heading in the captured selection version.
The heading supplies the raw zero-context hunk IDs in the same declaration
scope. Visual commands use the raw coordinates of each selected row.
A combined Full/All modification selects both sides. A structural row
selects the full old and new line ranges of its matched syntax unit,
deduplicated by the old start line. The edit captures the
pair at its own offset so unselected neighbors keep their relative order.
The host retains each removal's old line and byte column. Status projects
the removed bytes into the editor copy with strikethrough. It maps the
cursor back to the source column before capturing input. Enter on a removal
uses `open_removed` at that anchor. Other columns open the current source.
Visual copies wrap selected removal fragments in tildes.
Discard and stash use their existing target units.

Only the initiating document's accepted update carries `origin`, the input
view and sequence. Lua registers the requested movement before dispatch.
The first matching publication consumes it regardless of whether the event
or the reply arrives first. Other splits preserve their own reading position.
New user navigation supersedes a pending advance. Settlement, correction
and later syntax projection follow passive refresh rules.

For an edited span, keep the visible predecessor still and continue after
the last affected line in original display order. A removed hunk or file
uses the next sibling, then the previous one. The destination section
receives focus only when the source section empties. For a whole-file
unstage from a window already at the top, anchor the viewport to the start
of the buffer instead of pinning the successor's screen row. This keeps the
repository header visible as the Unstaged section grows, when the cursor
still fits in the window. Scrolled windows keep the source-section anchor.

Stage and unstage use one native mutation journal per worktree, shared by every open Status document. Admission returns an `accepted` `StatusDelta` before Git runs, holding one confirmed observation and an ordered predicted index. A second action resolves against that prediction. Closing a view never releases an admitted write.

The journal builds one set of affected paths per prediction. It uses that set to reuse loaded sources from either side of a file without scanning the write targets for every file. Git still receives targets in order. The writer looks up each target's precondition by raw path, and the journal indexes completed paths and observed records once when the write settles.

For dense changes, the host merges the sorted affected files with the existing
inventory in one walk and emits contiguous edits per section. Sparse changes
still use indexed lookups. A subscribed Status editor gets the prediction
through its document event and a small acknowledgement through its input request.

An unfiltered whole-section write with unloaded sources captures its targets in
display order. If those paths move one-to-one into an empty section, the host
keeps that order instead of sorting a replacement inventory. The delta retires
each source handle and gives the destination a fresh one. For a collapsed row
with the same path, change, origin and counts, Lua reuses the base heading.
It resolves each move against that step's base even when two queued updates
share a redraw. Loaded bodies, overlapping sides and changed headings still
use normal reconciliation. None of these display shortcuts authorize a write.

Staging an already-staged selection, or unstaging an already-unstaged selection, completes without a write or an error. Inventory refreshes retain bounded selection history. Queued whole-file Ignore and Unignore actions can cross an unrelated revision change only after validating every original file's identity, section, source generation, and observed source. Section selections retain their original membership; newly appearing files are not added. Hunk selections and Discard keep their stricter revision checks.

The editor reads the default-on **Detect extractions** preference when
opening Status and BranchDiff. Tab toggles the original block on a linked
call. Each expanded deletion points to its call so Tab can collapse it.
Enter or `.` on the `<inline>` marker follows the call's link to the extracted
function's name. On the extraction label, those keys follow its return link.
Navigation requests missing pages while the same origin, generation,
window and cursor remain current. A selection snapshot retains the raw hunks
for collapsed calls, including an independently deleted attached comment.
After validating the selected rows, stage and unstage include all raw edits
for each touched extraction. Expanding the call
removes this coupling. Other actions retain ordinary selection rules.

For Visual stage and unstage, Lua submits each selected visible body row. The
captured body maps changed rows to a raw hunk and a line on its old or new side.

Inline headers display the basename with the mapped line range. A thread
keeps its original source snapshot independently of the current placement.
Status stores threads by worktree and HEAD. BranchDiff stores them by worktree,
checkout, and comparison reference, shared by whole-branch and single-file
views. A commit review uses repository identity and the full commit ID.
Branch anchors retain the resolved base even when the branch moves.
Each thread entry keeps the session and opening input that produced it.
Forge records the matching exchange ID when available and renders only that
exchange. A thread archive does not modify Harness history.
Status shares the published raw-hunk and changed-row indexes with the captured
selection. It reads block identities and target ranges directly from the
addressed body revision.
Context and diff headings carry no line edits. A selected file heading represents
the whole file when its body is absent from the selection. The journal captures
line edits against the same source as hunk edits, preserving exact removal
offsets even for repeated lines. Partial replacements keep surviving old lines
before new lines within each raw hunk.

Each action has its own precondition:

- **Whole-file staging** writes the worktree content current at execution, and requires no unchanged index entry. At execution it drops any path absent from both the worktree and the index, because that path's deletion is already staged and Git rejects it as an unmatched pathspec.
- **Hunk and line staging** check displayed worktree metadata at execution and again before the write, verify the exact index source, and reject a changed source without applying the patch.
- **Discard** fingerprints content and validates the selected source. Its confirmation keeps the captured target and rejects changed ownership.

Every policy observes cancellation, deadlines, and HEAD validation. Metadata sampling cannot detect edits that preserve every sampled field.

The writer sends adjacent compatible targets in one command regardless of file count. An unfiltered whole-section stage or unstage keeps its intent while queued. After earlier writes settle, replay updates its targets without converting it into a file selection. With a HEAD and no conflicts or Forge ignore markers, the writer can use the worktree root (`-- .`). Just before running Git it checks that the command would not include another changed path. Otherwise it sends the captured paths through stdin as NUL-delimited literals. The root command follows normal Git semantics if another process edits the checkout after that check.

Queued replay borrows the journal's verified path and source records. It stages
index predictions and edit transitions in queue order, then installs both once
the write intent validates the surviving targets. A partial edit carries its
existing selection through replay when its baseline already matches the index.

After a successful root stage or unstage, the writer confirms the index change
with one whole-worktree status enumeration and one metadata sample. HEAD,
index stamp, and repository generation must still match. This observation
can age if another process edits the worktree. It is not proof of unchanged
file contents for a subsequent hunk edit or discard. Those writes still check
their own sources at execution.

Failed or uncertain writes and writes to captured selections retain two verification
passes. For captured selections the status reader and the writer's index and HEAD
queries use literal paths when there are at most 100 and their names plus separators
fit in 8 KiB. Otherwise they enumerate without pathspecs and filter by raw path
in memory. This threshold changes how Forge reads, never which files it writes.
A failed group marks all its targets uncertain, keeps completed earlier groups,
and leaves later groups unstarted. An unverified write quarantines conflicting
writes until a read-only observation reconciles them. A HEAD change cancels queued mutations.

When confirmation changes a file's source generation but leaves its heading
text identical, Lua updates the unloaded file's model and drops any count
decoration from the old generation without reinstalling the row or folds.
Counts included in the confirmed heading stay visible. Loaded bodies that
changed generation still go through normal body invalidation.

Each verification metadata pass resolves the worktree root once, shares resolved
parent directories among siblings, and checks their resolutions again before
publishing. The next pass starts with an empty cache. Content reads and writes
do not use these cached resolutions.

Forge Ignore on a staged file unstages it first, including both rename endpoints, and saves the ignore marker only after the unstage completes.

For whole-file moves, Status and branch review reserve successive targets by
file ID without moving the cursor. The cursor advances when the updated rows
appear, not while the outgoing file still fills the viewport. An acknowledgement alone
does not release an index move whose accepted update has not appeared yet.
Partial edits keep their source position until the host publishes the updated diff.
For Ignore the editor predicts the cursor, not the marker:
the row changes section only after persistence succeeds. A marker-only change
reuses the document's observed paths rather than rescanning the worktree when
the document revision still matches and no index operation is pending.

A whole-file stage can replace the index without an edit mapping between the
old and new hunks. Status assigns fresh identities to unmatched display hunks.
A queued write targeting an old hunk still requires a matching edit.

## Stashes

Status lists native Git stash entries by reflog position and object identity.
Lua owns the active destination and the inline fold. The section starts folded
and appears only when there is a saved stash. Expanding a stash opens
immutable comparison documents for its saved index, tracked worktree, and
optional new files. Those documents use the ordinary Status body loader. The
renderer groups new files with unstaged changes.

The status service captures each file or exact forward and reverse raw edit
from its owning document. The Git writer reserves the worktree, index, and
shared ref scopes. It prepares source and destination trees using disposable
indexes. A temporary merge must succeed on both sides before the writer checks
the real checkout and publishes anything. The writer saves a standard Git
stash before removing selected edits from the checkout. For a partial restore,
it keeps the original stash until the checkout update succeeds. A failure in a
later write can leave both copies reachable.

Updates to an existing entry take Git's reference and reflog locks and
revalidate the selected position and object. Replacing an entry preserves
the order of the other stashes and repairs the reflog links around it. Apply
and pop use the captured object with index restoration. Pop drops the entry
only after Git applies it successfully.

Drop captures the visible stash headings in the cursor or Visual selection and
sends them in one request after confirmation. Discard uses the same flow when
the only action targets are stash headings. The writer validates every captured
position and object under the Git locks before changing the stack.

## Mutation admission

Each `RepositoryStore` owns one `MutationCoordinator`, which keeps at most 64 operations. Index and worktree-file scopes use `WorktreeId`, and shared-reference scopes use `GitStorageId`. An operation starts only after every earlier operation with an intersecting scope finishes, including queued ones, so a multi-scope operation cannot be bypassed. Dropping the `wait_start` future cancels a queued operation.

Cancelling a running operation sets a flag without releasing scopes, and the process owner keeps `AdmissionGuard` until termination is known. Dropping a running guard marks the operation abandoned and quarantines its scopes for the coordinator's lifetime, because the process may still be writing.

## Status during concurrent edits

Display observations use one complete status enumeration. Files created or changed afterward appear on refresh. Inventory samples metadata directly for worktree-side paths, including deletions, binary files, and submodules. Reconciliation treats a path without sampled metadata as changed, so every worktree-side path needs it for an unchanged refresh to keep its file generation. A batched worktree count must match the stamp of the displayed file. HEAD and index consistency, cancellation, and repository generation checks remain enforced. Verified observations and comparison snapshots still reject changed status or worktree metadata, and mutations acquire their own exact preconditions rather than treating displayed inventory as write authorization.
