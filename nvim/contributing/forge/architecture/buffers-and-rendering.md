# Buffers and rendering

A late response that overwrites newer text, or a refresh that moves the cursor while the user types, makes a generated buffer untrustworthy. Rust therefore owns canonical document state and render projections, Lua owns Neovim buffers, windows, and unsent editing, and revision, source, and view identities reject stale work before it reaches the screen.

[Diff presentation](diff-presentation.md) covers how diffs become rows, and [Timeline](timeline.md) covers the Harness transcript. Service boundaries are in [Host and protocol](host-and-protocol.md).

## Document ownership

Diff documents hold immutable analysis handles. The view owns folds, filters, context and pagination. The presenter places virtual removals beside the revised text and computes byte offsets after visibility substitutions. A buffer row can carry several original edit targets, each of which stays local to its source file.

`crates/forge-buffer` owns generated text, document revisions, editable regions, targets, folds and width measurement. Its `edit` module tracks region revisions, pending saves and merges for issue and pull request documents. Status and standalone source documents share `delivery::BodyState` and each service controls its own transitions. `forge-markdown` lays out Markdown and identifies suggestion fences. A consumer supplies the operation that turns a validated suggestion into diff blocks. A rendered Markdown block carries real text rows, styles, link targets, and byte ranges that map displayed text to its authored source. Opening a non-Harness view never creates a Harness session.

`forge/buffer.lua` owns each physical buffer replica: its metadata namespace, applied revision, changedtick, block sequence, and editable owner. Patch preflight checks the base revision, changedtick, decoration handles, disjoint edits, row coverage, and metadata boundaries before anything is written. Application runs synchronously on the main loop, and the revision advances only after text, metadata, and row counts succeed. A partial API failure marks the replica desynchronized rather than claiming rollback, and snapshot recovery validates the complete candidate before replacing text.

An external buffer wipe revokes the replica, while an ordinary close removes its callback before deleting an owned buffer, so reentrant cleanup cannot delete twice. After a host is replaced, explicit invalidation revokes the old replica but keeps its text for the replacement, and stale patches cannot address the new owner.

## Atomic publication

When a filter hides the first row of a fold heading, the heading starts at its
first remaining visible row. The fold ends after its last remaining visible
row. Both positions use the same filtered projection as the displayed text.

Snapshot validation borrows the incoming block sequence and checks the same
identity, range, and fold invariants as a sequence edit. Streamed prose and tool
output use the current steering and unfolded-response state until a timeline
operation changes the exchanges that own it.

Timeline insert and replace operations identify the entry in the current
revision. Transcript projection borrows that entry from the presentation owner
before publishing buffer edits. Message revisions use the existing block
identity for text changes. A visibility or role transition reprojects the
containing transcript entry, using the selected child exchange as its source
when a child transcript is open.

Full timeline projection and single-message replacements both call
`forge-session-view`'s `ExcerptCache::render`. It applies retained suggestion
pages, verified context rows, syntax captures and formula results to the
Markdown block from `forge-transcript`. It returns links, edits, pending
syntax and append state alongside that block. Harness binds the actions,
reads workspace files and schedules unresolved work. If a preview expansion
fails, the cache restores the previous extent and discards the new page stream.

The canonical document records inserted and removed entry identities for the
loaded section owner. That owner resolves changed entries by index and applies
their projections in source order. If a block transfers between entries, the
owner removes its old loaded entry first, then projects the changed entries
with the block in its new location. An explicit scope replacement reads the
source order by reference and resolves retained positions through the loaded
entry index.

The initial indexed document projects every local exchange summary with its folds closed.
Opening a fold loads its addressed content under the existing block identity. Its direct
children are complete and ordered, and nested folds load on their own expansion. Resizing
reflows the visible projection while keeping its open folds and cursor anchor.

Indexed transcript expansion places confirmed native steering within its owning exchange
using the provider-reported source slot. A steer dispatched as a continuation turn's
prompt can precede the first native item at the same slot. The relative position and
introduction event order distinguish those rows. The saved projection keeps the selected
response's live block identity so the editor can retain its viewport when the exchange settles.

An answer with check dependencies is eligible to be the exchange's selected response
when delivery of each required result precedes it. Earlier text stays in activity.
The saved summary addresses the selected response by its source position and text range,
so opening the summary does not load the result bodies.

For a tool lifecycle update, the transcript finds the tool's source node in its
owning exchange. When the call stays in its retained group, the transcript updates
the tool row, the group heading, and the exchange heading. A change that adds
outcome rows or moves a fold uses entry projection.

An adjacent call at the active exchange's source tail can extend its existing
Tools group. The transcript inserts the call after the preceding tool's fold,
updates the group and exchange headings, and extends the enclosing folds that
end at that position.

A vacant response slot can accept the first visible answer in an exchange's opening turn.
The host records the slot during projection and checks the source tail,
exchange identity, and owning turn before appending the response block.
Question and result dependencies, a prior answer, or a fold that changes when
an answer appears require entry projection.

A buffer text snapshot shares immutable packed row pages. Replacing a tail
retains the prefix pages and builds only the changed rows. For a stable block
identity, the patch generator skips shared pages while finding the changed
span. The wire format still carries ordered rows, independent of the host's
page boundaries.

The transcript uses the timeline's root and managed-agent indexes to resolve
the exchange behind its speed label. A child transcript reads only the
exchanges indexed for its selected run.

Updates validate source identities, ranges, and revisions before publication. `forge.cooperative` prepares large updates in slices of about four milliseconds or 1024 work units, keeping the committed frame visible and cursor movement available. Each resume checks the document owner, host generation, buffer validity, and changedtick. A completed update then publishes text, metadata, node ranges, and view restoration in one non-yielding callback.

`forge.infra.render_loop` arms one timer for the earliest active animation deadline. Its scheduled callback samples the monotonic clock once, skips missed frames and checks each subscription again before drawing it. Status marks, generation progress, the live commentary dot, Git status, the MCP picker and progress notifications share this wake. The last cancellation closes the timer. Host responses and input still publish directly when ready.

Each attached transcript window fades the fixed `◉` commentary marker from gray to white and back over 1.6 seconds. Only the marker row redraws when the shade changes. The window cancels its subscription when the answer replaces the commentary or the window detaches.

An exchange timestamp occupies a virtual line above its opening block, aligned with the gutter. The replica owns the extmark alongside its other layout marks. A shared timer refreshes changed labels every minute without changing the buffer text or its revision. When the opening is the first visible row, the window reserves one row of top fill for the label.

Harness schedules one geometry pass for a burst of window resize events. Each transcript view compares its current width profile with the last successful open or resize. While a request is outstanding the presentation keeps the latest desired profile per view and compares again on completion. A failed resize remains eligible for retry. Composer edits that change height still reposition status immediately.

The host emits one text edit per changed block when a replacement keeps its block identities, so two distant changes never replace the rows between them. A growing message row keeps immutable fragments in the document. When the displayed block shares the append's exact base, the patch carries the new bytes and the previous row's byte length. The replica validates that length before appending with `nvim_buf_set_text`. Readers that need a complete row materialize it on demand, and a collapsed preview reads only its visible prefix. `apply_text_edits` diffs a multi-row replacement against the buffer and writes only the differing row runs, because Neovim charges Tree-sitter and extmark bookkeeping for every replaced row.

The shared replica can yield between complete patches. Harness commits all patches from one transcript sync and its matching status before the next redraw. The first patch or snapshot can yield during preparation. The remaining patches commit synchronously so a preview, its commentary fold, and the corresponding status row appear together.

When a text edit keeps a block's row count and presentation metadata, the host
sends only the text edit. The replica reuses that block's metadata and
revalidates its boundaries against the updated rows.

A block can provide an optional `marker_highlight` on its metadata. The replica
uses it for the visible marker while keeping the layout's semantic capture
available to navigation and response reveal.

A subtree splice checks for unchanged blocks before consuming the replacement.
The document moves each changed run into its transaction alongside any
enclosing fold updates. It validates their combined ranges and identities
before advancing the revision.

Generated buffers use the Rust Markdown projection. Lua applies its captures and actions without starting a Markdown parser. The host uses authored text to lay out table columns and produce physical continuation rows. Nested cells carry their authored identity and any whitespace omitted at a wrap. A same-cell characterwise yank joins those ranges in reading order. The other selection types use ordinary buffer positions.

Neovim repeats background padding on the first screen line as well as wrapped
lines. `decorations.lua` limits that padding to leading whitespace. A hanging
list indent can extend past a literal sign in fenced code.

Forge uses the same `RenderMarkdown*` highlight groups as render-markdown.nvim for headings, code, links, list and quote markers, rules, math, HTML comments, and tables. Forge emits the same `markdown_inline` highlight groups as Neovim's Markdown Tree-sitter highlighter for bold, italics, and strikethrough. Theme overrides apply to both renderers. Each heading uses its level's text and background groups. The background spans the heading with one virtual space at the right edge, keeping copied text and source coordinates free of padding.

The writer captures every attached window's cursor and viewport immediately before that commit and restores them in the same commit, so movement during preparation is included, and no snapshot crosses an asynchronous boundary. In Visual or Select mode it also captures the anchor and restores both endpoints with their type and direction, clamping each independently, so a replacement cannot extend a selection into appended rows. A replica with `preserve_topline` retains the top row's source identity separately from the cursor. Harness uses it so removing progress below the top row does not move an unchanged prompt down with the cursor.

For a composite publication, `buffer_view.transaction` encloses the physical
patch, logical row adoption and card rendering. Only the outer writer restores
the windows. A view policy can resolve a cursor and an independent screen
anchor against the committed layout. The shared writer compensates for row
displacement and measures the remaining display offset after wrapping and
virtual lines. [Status](status.md#refresh) supplies this policy for live diffs.

The replica's `before_commit` callback runs at that same boundary. Harness uses it to save outgoing timeline views.

Harness applies presentation-level navigation after the transcript and status
commit. New live-exchange revisions follow the tail while the owning composer
or a floating popup entered from it holds focus. When focus is outside the
transcript, a newly completed exchange aligns to the bottom if its prompt
through tail fits, or places its prompt at the top otherwise. Both decisions
use current focus and window geometry. See [Timeline](timeline.md#transcript-window-and-pickers).

A displayed transcript synchronizes on every `document_changed` wake, with one request in flight and one trailing refresh for wakes that arrive mid-update. The host's 16 ms output window ([Timeline](timeline.md)) is the only pacer of streamed text; an editor timer only added latency, and on Windows `vim.defer_fn` rounds a sub-tick delay up to the 15.6 ms system tick, so a nominal 17 ms wait measured about 31 ms. A transcript that no window of the current tab page shows synchronizes once a second instead, which keeps it inside the host's retained patch history without spending the displayed session's main-loop time. `TabEnter` or `BufWinEnter` synchronizes it at once, and so does any wake that arrives once it is displayed. A composer text edit notifies the composer geometry observer only when it changes the composer height, and the winbar and tabline are rewritten only when their text differs. Closing the view cancels its timer, and host replacement cancels preparation before publication.

The sync handler serializes a contiguous patch chain directly from the
presentation's retained history. A revision gap produces a full transcript
snapshot. Each sync leaves the retained patches available to other views.

The transcript retains authored Markdown independently of its display. A
byte-identical prose message accepts a direct append while the new bytes
preserve that invariant. The renderer can also construct a source seam after
a sealed top-level paragraph or heading and a blank line. With no global
reference or footnote definition in scope, an append can reparse the suffix
and keep the prefix's rows and actions. The suffix uses authored byte offsets
for link identities. A top-level code fence can split a live message into
independently rendered blocks. Prose-only replies keep their single message
block and preview. The first block keeps the message node and
continuations use their authored byte position for identity. The host replaces
the active tail and updates the enclosing activity fold in one edit. Later
prose patches leave earlier code rows, targets and captures in place.
An unfinished fence displays literal rows while its language analysis waits
for the closing delimiter. A new reference definition or a change to the
message classification can require a full projection.
A table's header and all cells participate in a single layout, so a newly
streamed cell can revise widths and physical rows across the table.
Stable-block patches share complete changed row pages with their source and
copy only selections that cut through a page. A loaded message preview
refreshes from its own fold when the fold remains present, leaving sibling
blocks in the same exchange in place.
The preview resolves its visible boundary before building annotations. It
copies the retained targets and decorations with their clipped ranges and
preserves the message node's identity.
The three-display-row response preview reuses a proven boundary across appends.
Unicode measurements read progressively larger UTF-8 prefixes of a
fragmented row until a completed word or grapheme establishes the cutoff.
An unfinished word whose width decides prewrap still needs an exact
measurement. A proved cutoff survives later bytes on that row.
Nested renderers reduce the available columns for their margins while
borrowing the viewport's character widths and tab stops. A retained paging
quota keeps the immutable display profile available for later rendering.

## Editable regions

An agent-facing editor registers its buffer with `forge.shared.prompt` and gives
it the destination of the authored input. The registration supplies the workspace
for file completion, provider for skill and model choices, and session or profile
for model changes and picker actions. The view owns its layout and submit action.
An async response may update a prompt while that registration and its destination
are current.

The attachment editor binds each inline label to a source path. Draft capture
returns authored text, ordered paths, and editor positions for the selected
sources. A picker opened from that draft preserves the input and restores its
focus when the destination still owns it.

Returning from a code action picker runs `BufEnter` and reconstructs the text
owner. Harper compares the owner fields, including the workspace and editing
guard, before invalidating pending actions. Focus changes alone preserve them.

The Harness composer gives its visible Blink completion menu first use of the
history keys. With the menu closed, prompt history starts only from an empty
composer. Up uses native cursor movement while editing an unsent draft.
While browsing, `prompt_history` tracks typed keys and ends the selection on the
first key outside the configured history bindings. Leaving the composer or changing
its text independently also ends the selection, with the current draft intact.

With indexed history, Up reads one cross-session draft at a time from the host,
using the last returned cursor to ask for an older entry. Down revisits the drafts
already read and returns to the original composer. Pending admissions and explicit
draft saves settle before a new recall starts. Replies apply only while the same
session owner, composer buffer, and browsing action still hold their authority.
Each submitted prompt retains its original text and ordered attachment paths for
recall. Draft capture numbers intact labels in text order within each kind.
The editor rebinds labels in recalled text using the ordered paths and appends
labels for older drafts that stored paths alone. Text alone never selects a path.

Completion sources mark the inserted byte range of each accepted Harness `@`
path or PR `#` issue and `@` mention with a buffer extmark. Insert-mode
Backspace deletes that range in one edit when the cursor is immediately after
it. The Harness composer's optional Normal-mode deletion command and the PR
view's Close binding both act on the range when the cursor is on its final
character. Outside that position the shared prompt delegates deletion to native
`x` with the requested count and register. Each view installs Backspace before text correction attaches so
text correction can wrap the mapping and delegate to it.

`forge/editable.lua` owns region anchors and locally pending text. Native `on_bytes` validates the change, shifts later anchors, records the field, and suspends generated text synchronously, but it never sends an edit request.

Explicit save and submit actions call `capture_draft` for an immutable capture of the document, region, base revision, sequence, and exact text. `saved_capture` advances accepted revisions and clears only pending values whose sequence matches, so newer typing stays dirty. Generated patches wait while drafts remain, and closing a dirty buffer hides it instead of discarding it.

The shared guard restores the accepted text when an edit crosses a header, footer, or source boundary, without sending the invalid edit to Rust. `forge/draft_comments.lua` owns local comment creation, deletion, focus, and collapse for plan and PR comments. `forge/draft_source.lua` maps generated source coordinates to physical rows for syntax, folds, navigation, and selections.

By default, a fold applies to the whole thread. A view can return a stable key from `message_fold_key` for any message that folds independently. The comment box draws `...` in place of that body. Capture still reads the complete annotation, and toggling the message leaves thread subscriptions alone.

The GitHub editor supplies a field policy to the native attachment. It checks inserted line breaks as well as the removed range and blocks capture during paste or repair. Unchanged rows survive generated snapshots to avoid adding redundant changes to Neovim's undo tree.

## Folds

Forge keeps collapsed descendants out of the Neovim buffer instead of using native folds. `forge.nodes` indexes source ranges and resolves expansion actions, and `forge.node_projection` projects only visible rows and reuses unchanged blocks. Expansion belongs to the document, so every window showing it sees the same rows. Harness applies its Rust-owned projection directly.

Expanding an unloaded node keeps its heading visible while content loads. Closing it during loading cancels the intent, so a late response cannot reopen it.

## Views

`forge.infra.buffer_uri` encodes document IDs and file paths for Neovim buffer names. It puts IDs containing colons after an empty authority, as in `Issue:///issue:123`, so Neovim does not interpret part of the ID as a port. Diff and revision views encode the file name before appending their buffer fragment.

`forge.status`, `forge.local_diff`, `forge.source_document`, and `forge.walkthrough` bind native services to editor views. Physical rows hold source text only, and gutters are inline virtual text, so selection, yank, and search see real code.

Forge's shared view bindings leave prefix resolution to Neovim. A local `o`
does not consume the first key of a longer binding such as `ok` or `onr`,
even when another plugin installs that binding after the view opens.

`forge.window_presentation` saves window options before a view applies its own, and restores only options that still match. Forge writes temporary gutter settings with `:setlocal` scope for the displayed buffer in that window. When a source file opens, Neovim selects the file's own options without Forge rewriting them.

Mixed native documents never receive the editor-wide syntax highlighter, Otter, or whole-buffer Markdown parsing, because Markdown syntax would overlay diff rows.

Status keeps file bodies separately from visible rows. If a generation change discards a body delivery, the renderer requests a full body snapshot before accepting a patch whose base is missing.

## Conventions

A diff gap occupies an empty physical row. Each entry in `metadata.gaps`
has a unique block-relative row and ID, a positive remaining count and
at least one direction. Nesting and slicing move the row with its gutter.
The decoration provider draws the band per window. Ordinary selections
skip it, while explicit gutter selection copies the displayed control once.

The shared picker owns its modal buffer, mappings, input overlays, and cleanup.
The worktree and GitHub pickers store independent pin and archive markers under
`stdpath("state")/forge/`, keyed by checkout path or GitHub item identity.
GitHub previews apply snapshots to a read-only replica. When the first folds
arrive after a flat header, the projection publishes a full snapshot to establish
the base for later patches. Description styling reads the committed region
directly, so the preview can render Markdown without starting text correction.
It reserves an empty body row directly below the top border.
It renders the pin in the first cell inside the border, followed by one space.
Unpinned rows and headings reserve the same two cells so their columns align.
It gives the picker 12 content rows or more when the host can fit them, with
two additional rows for the straight top border and footer. The side and
bottom border cells draw no lines. Bottom placement uses the status line
for the footer and leaves the command line clear.
The Usage picker shares that lifecycle and stops its reset countdown timer on disposal.
A picker page with `read_only = true` uses the shared column and section layout
for scrollable content and leaves row selection and confirmation disabled. An
empty section heading adds a gap between groups.
The session and worktree pickers use `section_dividers` to show headings only
between visible groups. The first result follows the column headers directly.
When both groups match, one blank row precedes the Inactive heading.
The layout reserves one blank row above the border footer in its fixed suffix.
Options can supply structured `child_field_list` entries with `label` and `value`
strings. The shared layout aligns their value column using display-cell widths,
preserves nested label indentation, and wraps values beneath that column. Labels
that leave no room for values stack above them. Existing `child_line_list` entries
retain prose wrapping, and both forms belong to the option's child row range.
Its optional `page_navigation = "tabs"` presentation uses the same `page_list`
and per-page selection state as ordinary pickers. `page_navigation.title`
places tab labels after the picker name in the top border, separated by middle
dots. The active tab and selected row share `ForgePickerSelected` across editor
and Harness windows. Narrow headers keep the
selected tab and nearby labels, with arrows for hidden tabs when space allows.
The shared page commands bind Tab and Shift+Tab alongside the arrow and bracket
aliases. The picker preserves field and feedback bindings where a page uses
them. The search field also accepts the Tab bindings for tabbed pages.
Tabs leave every content row available to the page and its input overlays.
The selection context includes the first and last visible option indices in
the filtered page. A source can fetch details for those rows without loading
the rest of the list.

Configuration uses one row per setting. Its `size_ratio = 0.8` and
`width_ratio = 1` size the bottom-left window to the host's full width and 80%
of its height, capped at 30 rows including the border and footer.
Short categories pad the list area so switching categories keeps the window fixed.
Configuration opts into `field_details_pane`. At 104 content columns or more, the
field grid uses the left 55% and the right pane describes the focused field.
The viewport appends details after scrolling, measuring padding in display cells
and highlights in bytes. Narrow windows reserve two help rows below the list
with an ellipsis for overflow. A field with `read_only` keeps focus and help
while the picker suppresses field actions. Its optional `suffix` follows the value.
Configuration preserves
caller-supplied field descriptions and uses its static description table only as a
fallback. Sandbox fields compute their text from the current mode, access scope,
and provider capability on every rebuild. Sandbox preferences use muted styling
when ineffective and remain editable; their saved value is separate from the
provider-resolved runtime access policy. Category identity belongs to each row,
so different tabs can use the same subsection label without misrouting fields. Other field pages
retain automatically sized focused-field help beneath the list.
Configuration pages also set `toggle_on_confirm = true`: Enter toggles boolean
fields and activates other fields. Space retains its generic toggle binding.
The shared picker renders command hints in the bottom border. Shared command
specs mark the default pins and supply the labels and configured keys for
hints and mappings. Pages can request contextual hints. The footer fits whole
hints to the available width, keeping shared pins ahead of contextual hints.
The help popup continues to list every available mapping. A page can also reserve a display-cell
fraction for one column so its width depends on the frame width even as search
changes the visible rows.
Item counts and keyboard-settling notices appear in the title. The help popup
opens above the picker and lists its effective buffer bindings,
including caller overrides and aliases. Closing help preserves selection; closing
the picker also closes its help window.
Settings uses the shared Tab and Shift-Tab bindings to switch categories, with
`[` and `]` as aliases. Left and Right change the focused setting's value.
Category navigation wraps at either end, while Up and Down stop at the first and
last settings rows.
Approval timeout lives under Permissions → Tools and occupies one field. Its ordered choice editor
use Up/Down to select `15s`, `30s`, `45s`, `60s`, then whole minutes from `2m`
through `60m`; the endpoints clamp. Enter saves the selected value, and Escape
cancels without changing the persisted duration.
Rapid timeout changes keep one request in flight and merge newer pending values
per field. Completion never replaces a newer pending edit or updates a different
session; failures settle their callbacks and allow pending edits to continue.

The picker owns inline editing for input fields through `on_field_submit`.
Enter opens an editor over the value; Enter submits its draft, and Escape cancels
before submission. Field metadata supplies numeric bounds or ordered choices.
Choice editors use Up/Down and do not accept free text. Invalid input and save
failures retain the draft and use the fixed help area for the error. Saving blocks
duplicate submission, and completion callbacks are scoped to that editor instance.
Redraws preserve its buffer; replacing or closing the picker disposes of the editor.
Compaction thresholds instead use a shared choice picker with 64k, 128k, 256k, and
512k presets, stored as 64,000, 128,000, 256,000, and 512,000 tokens respectively.
Main and Background model sections each end with Compact and Threshold settings.
Main and Ask choices use the configured session's catalog from
`views/harness/provider_catalog.lua`. Background rows use the Background
controller's settings and catalog. A Background settings failure, such as an
unresolved generation provider, disables only the Background rows.
Ask settings begin with an Override toggle. Turning it on copies the current main
model and compatible tuning into the existing Ask override; turning it off clears
that override. While off, Model, Thinking, and Speed display the inherited main
settings and reject changes.

`PickerState.capture` creates a detached snapshot of page, row, field, query,
draft, and multi-selection state. `Picker.update` captures immediately before
replacing the specification, and `PickerState.restore` resolves surviving page
and row identities against the new content. Callers use `Picker.capture_state`
at departure to a child editor and supply `resume_state` when reopening. The
snapshot belongs to the originating picker owner and lasts only for that editor
interaction. Harness configuration also checks its session and view revision
before returning, so an old child response cannot replace a newer view.

- **Request guards:** Asynchronous lookups stamp a request ID and discard results that arrive after a newer request.
- **Test seams:** A function that tests override through `dr()._x` must be called through `dr()._x` everywhere, never through a module-local copy.
- **Logging:** With Harness logging on, `ui.buffer.patch` times each publication stage separately, and `ui.document.slices` records preparation and commit durations.


## Persistent questions

The question picker consumes the session-owned question snapshot rather than the
single plan-acceptance elicitation. Optional arrivals update the count without
opening a window. Required arrivals may open it once in the focused transcript;
closing the picker does not remove the required gate. The picker puts the
question's name and requirement in the title and reserves its right edge for the
page position. The body starts with the question itself.

Each confirmation saves one answer. The shared picker retains page identity,
freeform input focus, cursor, and question text drafts across
updates. `C` edits instructions for the highlighted answer. `A` opens a green
clarification editor for that option without staging an answer. Esc in Normal
mode returns focus to the list. Leaving a blank prompt clears the input mode.
A nonempty prompt follows the selected option in the mode the user last chose.
`H` includes resolved history. Plan
acceptance retains its separate submission behavior.
