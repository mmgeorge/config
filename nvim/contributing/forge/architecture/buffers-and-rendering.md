# Buffers and rendering

A late response that overwrites newer text, or a refresh that moves the cursor while the user types, makes a generated buffer untrustworthy. Rust therefore owns canonical document state and render projections, Lua owns Neovim buffers, windows, and unsent editing, and revision, source, and view identities reject stale work before it reaches the screen.

[Diff presentation](diff-presentation.md) covers how diffs become rows, and [Timeline](timeline.md) covers the Harness transcript. Service boundaries are in [Host and protocol](host-and-protocol.md).

## Document ownership

`crates/forge-buffer` owns block documents, revisions, editable regions, targets, fold metadata, display width, and Markdown rendering. Its Markdown source map relates every source row to generated rows after wrapping or syntax removal. Opening a non-Harness view never creates a Harness session.

`forge/buffer.lua` owns each physical buffer replica: its metadata namespace, applied revision, changedtick, block sequence, and editable owner. Patch preflight checks the base revision, changedtick, decoration handles, disjoint edits, row coverage, and metadata boundaries before anything is written. Application runs synchronously on the main loop, and the revision advances only after text, metadata, and row counts succeed. A partial API failure marks the replica desynchronized rather than claiming rollback, and snapshot recovery validates the complete candidate before replacing text.

An external buffer wipe revokes the replica, while an ordinary close removes its callback before deleting an owned buffer, so reentrant cleanup cannot delete twice. After a host is replaced, explicit invalidation revokes the old replica but keeps its text for the replacement, and stale patches cannot address the new owner.

## Atomic publication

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

The canonical document records inserted and removed entry identities for the
loaded section owner. That owner resolves changed entries by index and applies
their projections in source order. If a block transfers between entries, the
owner removes its old loaded entry first, then projects the changed entries
with the block in its new location. An explicit scope replacement reads the
source order by reference and resolves retained positions through the loaded
entry index.

For a tool lifecycle update in an existing conversation section, the transcript
finds the tool's source node between the indexed follow-up boundaries. When
the retained group and its fold still belong to that section, it updates the
tool row, the group heading, and the section heading. The section's tool tally
and occupied intervals change with the call. A change that adds outcome rows or
moves a fold uses entry projection.

An adjacent call at the active section's source tail can extend its existing
Tools group. The transcript inserts the call after the preceding tool's fold,
updates the group and section headings, and extends the enclosing folds that
end at that position.

A vacant response slot can accept the active section's first visible answer.
The host records the slot during projection and checks the source tail,
section identity, and owning turn before appending the response block.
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

The host emits one text edit per changed block when a replacement keeps its block identities, so two distant changes never replace the rows between them. A growing message row keeps immutable fragments in the document. When the displayed block shares the append's exact base, the patch carries the new bytes and the previous row's byte length. The replica validates that length before appending with `nvim_buf_set_text`. Readers that need a complete row materialize it on demand, and a collapsed preview reads only its visible prefix. `apply_text_edits` diffs a multi-row replacement against the buffer and writes only the differing row runs, because Neovim charges Tree-sitter and extmark bookkeeping for every replaced row. A sync that carries several patches commits each patch atomically and yields between them, so a backlog costs frames and a withdrawn backlog rests at the last complete revision.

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

The transcript's Tree-sitter highlighter uses the installed Markdown highlight query with its `conceal_lines` directives removed (`render/harness/markdown.lua`). A highlighter whose query hides whole lines answers each visible row's concealment by parsing synchronously inside the buffer edit, which made every transcript edit wait on Tree-sitter. render-markdown hides fence rows itself.

The writer captures every attached window's cursor and viewport immediately before that commit and restores them in the same commit, so movement during preparation is included, and no snapshot crosses an asynchronous boundary. In Visual or Select mode it also captures the anchor and restores both endpoints with their type and direction, clamping each independently, so a replacement cannot extend a selection into appended rows. A replica with `preserve_topline` retains the top row's source identity separately from the cursor. Harness uses it so removing progress below the top row does not move an unchanged prompt down with the cursor.

The replica's `before_commit` callback runs at that same boundary. Harness uses it to save outgoing timeline views.

Harness applies presentation-level navigation after successful transcript, status,
and asynchronous Markdown decoration publication. Navigation checks the current
revision, timeline, and focus after rendering; it retains no viewport across that wait.
New live-exchange revisions follow the tail while the owning
composer is focused, or while a floating popup entered from the composer, such as a
permission review, holds focus. When focus is outside the transcript, a newly completed
exchange aligns to the bottom if its prompt through tail fits, or places its
prompt at the top otherwise. Both decisions use current focus and geometry, never
a saved cursor or viewport. See [Timeline](timeline.md#transcript-window-and-pickers).

A displayed transcript synchronizes on every `document_changed` wake, with one request in flight and one trailing refresh for wakes that arrive mid-update. The host's 16 ms output window ([Timeline](timeline.md)) is the only pacer of streamed text; an editor timer only added latency, and on Windows `vim.defer_fn` rounds a sub-tick delay up to the 15.6 ms system tick, so a nominal 17 ms wait measured about 31 ms. A transcript that no window of the current tab page shows synchronizes once a second instead, which keeps it inside the host's retained patch history without spending the displayed session's main-loop time. `TabEnter` or `BufWinEnter` synchronizes it at once, and so does any wake that arrives once it is displayed. A composer text edit notifies the composer geometry observer only when it changes the composer height, and the winbar and tabline are rewritten only when their text differs. Closing the view cancels its timer, and host replacement cancels preparation before publication.

The sync handler serializes a contiguous patch chain directly from the
presentation's retained history. A revision gap produces a full transcript
snapshot. Each sync leaves the retained patches available to other views.

The live transcript retains completed rows when Markdown preserves the source
text. Appends to headings, emphasis, tables, and ordinary code fences update
the trailing rows while the editor highlights the Markdown. A source-preserving
inline math tail keeps a split LaTeX delimiter across appends. Completing an
expression on that physical row normalizes from its retained opener and
shares the authored prefix. Expressions contained entirely in the new
fragment use a byte-offset append. A flat response with unresolved references records their earliest
paragraph and first definitions during the Markdown parse. When a certified
new definition arrives, the host reparses from the first affected paragraph
and keeps the earlier rows and link actions. The suffix renderer supplies
definitions from the retained prefix, checks for conflicting aliases and
proves that both parses have sufficient reference expansion budget. It uses
the original source offsets for target identities. After publication, the
dependency index replaces candidates from the parsed suffix and keeps older
candidates and definitions for later appends. Other reference environments,
source excerpts, and math whose dependencies can cross rows use full
message projection.
A plain final paragraph after a sealed blank line also streams past
completed inline links. The host verifies that the paragraph preserves its
source and that every target and capture ends before it. Safe appends keep
the earlier actions and text pages in place.
The parser can also certify a single final paragraph with ordinary text
after a link, bracket, or entity. Delimiter-free appends extend the same
physical row, keep earlier link actions, and advance any retained reference
candidates. A new delimiter or line returns to Markdown parsing.
Structured appends can reparse from a top-level block that follows a sealed
paragraph or heading and a blank line. The host advances that boundary as
later blocks seal and uses absolute source offsets for new link targets.
Earlier rows and actions stay in place. This path requires source-preserving
normalization and a parse without global reference or footnote definitions.
A plain table keeps the same host rows when its delimiter arrives. If a
top-level header contains link syntax, table cell boundaries can change the
links the host recognizes. The host retains the header's source boundary
and reparses it with the delimiter, preserving the earlier paragraphs and
their actions.
The renderer can also retain an open, top-level literal fence with a stable
source prefix. Its tail tracks indentation and delimiter runs across
appends so code containing link or math punctuation stays literal. A
possible closing fence hands the message back to full projection.
Stable-block patches share complete changed row pages with their source and
copy only selections that cut through a page. A loaded message preview
refreshes from its own fold when the fold remains present, leaving sibling
blocks in the same exchange in place.
The preview resolves its visible boundary before building annotations. It
copies the retained targets and decorations with their clipped ranges and
preserves the message node's identity.
The three-display-row fold preview reuses a proven boundary across appends.
Unicode measurements read progressively larger UTF-8 prefixes of a
fragmented row until a completed word or grapheme establishes the cutoff.
An unfinished word whose width decides prewrap still needs an exact
measurement. A proved cutoff survives later bytes on that row.
Nested renderers reduce the available columns for their margins while
borrowing the viewport's character widths and tab stops. A retained paging
quota keeps the immutable display profile available for later rendering.

## Editable regions

The Harness composer gives its visible Blink completion menu first use of the
history keys. With the menu closed, prompt history starts only from an empty
composer. Up uses native cursor movement while editing an unsent draft.
While browsing, `prompt_history` tracks typed keys and ends the selection on the
first key outside the configured history bindings. Leaving the composer or changing
its text independently also ends the selection, with the current draft intact.

`forge/editable.lua` owns region anchors and locally pending text. Native `on_bytes` validates the change, shifts later anchors, records the field, and suspends generated text synchronously, but it never sends an edit request.

Explicit save and submit actions call `capture_draft` for an immutable capture of the document, region, base revision, sequence, and exact text. `saved_capture` advances accepted revisions and clears only pending values whose sequence matches, so newer typing stays dirty. Generated patches wait while drafts remain, and closing a dirty buffer hides it instead of discarding it.

The shared guard restores the accepted text when an edit crosses a header, footer, or source boundary, without sending the invalid edit to Rust. `forge/draft_comments.lua` owns local comment creation, deletion, focus, and collapse for plan and PR comments. `forge/draft_source.lua` maps generated source coordinates to physical rows for syntax, folds, navigation, and selections.

## Folds

Forge keeps collapsed descendants out of the Neovim buffer instead of using native folds. `forge.nodes` indexes source ranges and resolves expansion actions, and `forge.node_projection` projects only visible rows and reuses unchanged blocks. Expansion belongs to the document, so every window showing it sees the same rows. Harness applies its Rust-owned projection directly.

Expanding an unloaded node keeps its heading visible while content loads. Closing it during loading cancels the intent, so a late response cannot reopen it.

## Views

`forge.status`, `forge.local_diff`, `forge.source_document`, and `forge.walkthrough` bind native services to editor views. Physical rows hold source text only, and gutters are inline virtual text, so selection, yank, and search see real code.

`forge.window_presentation` saves window options before a view applies its own, and restores only options that still match. Forge writes temporary gutter settings with `:setlocal` scope for the displayed buffer in that window. When a source file opens, Neovim selects the file's own options without Forge rewriting them.

Mixed native documents never receive the editor-wide syntax highlighter, Otter, or whole-buffer Markdown parsing, because Markdown syntax would overlay diff rows.

Status keeps file bodies separately from visible rows. If a generation change discards a body delivery, the renderer requests a full body snapshot before accepting a patch whose base is missing.

## Conventions

The shared picker owns its modal buffer, mappings, input overlays, and cleanup.
The layout reserves one blank row before the hint controls in its fixed suffix,
so the gap stays visible when the options scroll and the hints move to the border.
Options can supply structured `child_field_list` entries with `label` and `value`
strings. The shared layout aligns their value column using display-cell widths,
preserves nested label indentation, and wraps values beneath that column. Labels
that leave no room for values stack above them. Existing `child_line_list` entries
retain prose wrapping, and both forms belong to the option's child row range.
Its optional `page_navigation = "tabs"` presentation uses the same `page_list`
and per-page selection state as ordinary pickers. `page_navigation.measure`
reserves two header rows before `layout.build` wraps the page, and
`page_navigation.compose` adds category text after `layout.viewport` selects
visible content. Tabs leave the full popup width available to settings. When the
labels do not fit, the strip retains the active tab and nearby categories, with
arrows indicating more categories. Navigation still reaches every page. Action
hints wrap inside narrow popups and remain visible while content scrolls.
Composition shifts row anchors and preserves content byte offsets, so Unicode
tab labels do not displace highlights or input overlays.

Configuration uses one row per setting. Its `size_ratio = 0.8` and
`width_ratio = 1` fix the bordered window to the host's full width and 80% of its
height, anchored to the bottom-left.
Short categories pad the list area so
switching categories does not move the window or its bottom help area.
Its pages set `field_description_height = 2` to reserve two help
rows above the key hints. The selected field's description or disabled reason
wraps within those rows, with an ellipsis for overflow. Empty help still reserves
the same space, so selection changes do not resize the popup. Configuration preserves
caller-supplied field descriptions and uses its static description table only as a
fallback. Sandbox fields compute their text from the current mode, access scope,
and provider capability on every rebuild. Sandbox preferences use muted styling
when ineffective and remain editable; their saved value is separate from the
provider-resolved runtime access policy. Category identity belongs to each row,
so different tabs can use the same subsection label without misrouting fields. Other field pages
retain automatically sized focused-field help beneath the list.
Configuration pages also set `toggle_on_confirm = true`: Enter toggles boolean
fields and activates other fields. Space retains its generic toggle binding.
The shared picker shows only the help shortcut in its normal-selection footer.
Item counts and keyboard-settling notices appear in the title. The help popup
opens above the picker and lists its effective buffer bindings,
including caller overrides and aliases. Closing help preserves selection; closing
the picker also closes its help window.
Picker-local `keymaps` overrides keep configuration navigation independent of
other pickers: Tab and Shift-Tab switch categories, with `[` and `]` as aliases.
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
