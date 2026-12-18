# Diff presentation and analysis

Each view that rendered its own diffs would disagree about hunks, gutters, and folds, and a slow comparison could stall the editor. `forge-syntax` owns source identities, parsing and shared worker admission. `forge-diff` computes raw edits, semantic comparisons and display rows. `forge-diff-view` projects those results into buffer blocks and owns view controls. Each layer accepts files regardless of size.

[Buffers and rendering](buffers-and-rendering.md) covers publication.

`ForgeDiffBeforeAfter` opens a standalone read-only source document. The host
discovers corresponding files and passes their complete source snapshots to
the shared diff projection. File headings are available on open and each
file's syntax and comparison are prepared when expanded. With a baseline
revision the command uses the existing repository comparison document.

Check configuration approvals adapt host-authored field diffs and helper source diffs through `forge.render.diff_component`. The shared picker accepts styled child content beneath expandable section rows, preserving diff spans through wrapping and scrolling. Approval controls remain owned by the permission picker; expanding a section never submits a decision.

## Source alignment

The engine admits compatible syntax snapshots when the language registers either declarations or normalized units. Declaration boundaries take precedence. Without a declaration query, the syntax layer compares normalized siblings within paired owners and supplies complete line ranges for unique named units. Duplicate keys, anonymous array elements and partial lines cannot establish those boundaries. Parse errors disable this fallback for the affected pair. The raw comparison keeps exact line edits even when no anchors survive.

The raw cache distinguishes syntax requests by grammar and keeps explicit line comparisons separate. The JSON fixture `adjacent_fields` exercises this distinction by selecting one of two neighboring field changes. Its second object repeats both keys.

## Shared presenter

`forge_diff_view::presentation::DiffPresenter` owns file and hunk headings, row styling, gutter widths, and fold boundaries for Status, PlanReview, PR and commit reviews, walkthroughs, and Harness change trees. Consumers supply rows, block identities, and domain targets, and the presenter never mutates repositories. It sizes gutters from the whole display group so chunks of one hunk stay aligned.

Plan Review and PR Review fit file headings to the width of the owning view. The formatter reserves cells for the change label and counts, then keeps the longest path suffix made of whole components. In an exceptionally narrow view, counts and then the label yield to the filename. Status applies the same rule in its Lua renderer after resolving the display path relative to the opening directory. These projections leave the paths used by staging, navigation, and review actions unchanged.

Removed rows use the old source's highlights. Added and context rows use the new source's highlights. The presenter preserves each capture's language and query priority and restores Tree-sitter's capture order after looking up a row. At equal priority, nested tokens can therefore supply their own foreground inside a highlighted declaration.

Within a replacement, a line containing a word can match on exact text after
leading spaces and tabs, even if it contains only one identifier. The matcher
still requires an unambiguous partner in source order. The inline view shows
the new indentation, while the raw diff keeps both sides for actions.

For a replacement inside a standalone multiline comment, the two opening
indents establish the margins. When corresponding rows match byte for byte
after removing those margins, the inline view shows them once without change
markers. Whitespace relative to the margin still counts as comment content.

When a callable signature expands from one line to several or contracts back
to one line, the structural matcher claims the complete signature on each
side, through the opening body delimiter. It compares tokens within those
ranges and matches surrounding lines only in the gaps. A preserved return
type therefore has one display owner without suppressing the same type at a
different source location.

The shared line matcher reserves exact property names first. For remaining
`key: value` rows, it compares overlapping three-character sequences in the
names without regard to case and scores the values separately. It pairs a
rename only when both sides prefer each other without a tie and source order
permits the match. The rule does not depend on a particular grammar.

When a bare value gains or loses a field name, Forge can pair the rows if the
value text and syntax kind match. For a multiline value, its unchanged closing
row must also correspond. This distinguishes a surviving object that gains a
name from a new enclosing object whose first token is also `{`.

On a punctuation-only closing row, Tree-sitter identifies the outermost list
that ends there. Forge pairs the rows when the opening lines correspond and
the list kind and text through the opening delimiter agree. An inner object's
brace can then appear as an inline addition without pairing unrelated closers.

Full and Semantic projections mark syntax-derived import groups with `import_row`.
The syntax outline uses the same leading-comment rule as statement alignment:
only contiguous, standalone comment siblings at the import's indentation attach.
Blank lines between grouped imports also belong to the group.
Neovim filters those source blocks in place according to the document's import
visibility choice. Showing imports restores their original coordinates and edit
targets without creating a heading or changing declaration folds.

For source-backed comparisons, the host selects changed old and new source
rows before building the Full or Semantic presentation. File membership uses
the same edit traversal. A declaration survives if its extent contains an
admitted edit, not merely because the unfiltered declaration was modified.
After choosing Full or a Semantic declaration, its cursor plans context from
the selected edits. Compact and syntax context use the same cursor for bounded
delivery. Content filters also apply to unchanged context. Unchanged
method boundaries can frame a surviving edit without admitting a deleted
method as a change. Context rows do not count toward file or declaration membership.
Documents without a source comparison use the editor's block filters.
Syntax colors and gutters use row offsets in the
displayed block. Status translates those offsets back to the original block
only when resolving action targets. Semantic declaration filters use the old and new
source extents. Full view uses the rendered row's change marker. The host marks
type alias and interface rows from the parsed sources in both presentations.

The Semantic outline keeps raw edits that lack a unique changed declaration,
but does not pull unchanged context or gap controls into that fallback. Expanded
declarations still show source context within their own extents.

### Editor selection

Lua identifies diff gutters from the presenter's line-number captures and hunk
headings from `ForgeHunkHeader`. A source line beginning with `@@` remains code.
`forge.gutter` keeps the cursor on the source side of inline virtual text and
physical padding, including on empty rows. Ordinary Visual motions skip hunk
headings. The decoration provider keeps their colors and the gutter colors
intact when a selection spans them. `forge.document_commands` removes headings
and physical gutter padding from yanks and quotes. Its explicit gutter selection
includes both, using the same layout to draw and copy them.

## Expansion and continuation

A split replacement keeps the combined block ID on the addition. Each
displayed deletion carries its own old source coordinate and raw hunk ID.
Both sides address the combined block for refolding. Splitting changes the
projection of a retained row without advancing its pagination cursor.
Both layouts use the same token comparison. Combined rows insert removed text
at its new-side position with strikethrough. Expanded rows show the actual
old and new text, using background highlights for changed tokens. Only a
syntax-confirmed wrapper pair whose removal leaves the matched text unchanged
gets strikethrough on the expanded old side. A whole removed row
has a deletion background without inferred token marks. Splitting unchanged
context keeps it neutral.

Expansion follows paired multiline delimiters in each source tree. When the
old and new openers appear separately, their visible closing boundary also
appears separately, and the same rule applies from closer to opener. A shared
context row becomes two context rows with side-specific source coordinates,
not two Git edits. Interior rows remain merged unless they are themselves
linked boundaries. Refolding the replacement restores its shared boundaries.

Source documents switch context independently of visibility and presentation.
Compact context uses the three-line hunk windows rather than enclosing syntax
scopes. Changing context rebuilds the retained pages from the same raw comparison.

`DisplayCursor::gap_between` checks the boundaries of an unchanged run
against raw edits. The source projection checks visibility and declaration
ownership, then records the interval alongside compact pages. Full view
retains preserved signature rows as context when their matched unit contains
a visible edit. Verified omissions between raw edits inside one display hunk
also get expansion controls. Full view
checks the existing syntax captures for an intervening declaration without
requiring semantic analysis. A shared gap
between groups sits before the lower heading. Rows revealed from its lower
end follow that heading. Neither end advances the page cursor.

`BlockMetadata.gaps` identifies each control by block-relative row, stable
ID, remaining count and allowed directions. The gutter owns the label.
Lua paints the full band per window and excludes it from ordinary selection.
The open and toggle commands prefer down and up respectively. A second press
waits for the first publication and resolves the same control again. Only
the host advances the two revealed lengths, by at most ten lines per press.
When a surviving bar moves down, the cursor follows it while the window
keeps its previous top line as long as the cursor fits. This lets the new
rows push the lower edit down. Upward expansion keeps its existing anchor.

Revisioned document inputs use `source_gap:<direction>:<remaining>:<id>`.
Status carries the same fields separately in `expand_gap`. Owners validate
the request against the published row and retained source. Saved evidence
without the source pair cannot expand. Plan Review uses its captured declaration
side for reference excerpts and excludes revealed rows from saved annotation
line numbers. Literal ellipses have no control metadata.

The editor controller in `forge.shared.diff_view` keeps pending choices by
heading and generation. A second Tab reverses the outstanding choice. The
editor stages the latest choice with the body and restores the previous one
if publication fails. Visible continuation markers request up to one more
window of lookahead. The timeline host checks the sequence and generation
again after preparing a comparison outside the presentation lock.

`forge_diff_view::view::projection` advances a private projection before publication.
Full source pages share immutable row batches. Status and ordinary PR files
format from the retained extent. A page that continues a hunk replaces the
exclusive end marker and keeps the published heading. Layout changes and
semantic regrouping can require a new projection.

Suggestion previews use line matching with a captured line offset. Both the
timeline and Status cards embed the first page in the reply. Later requests
advance the retained comparison and replace the containing Markdown block.
The surrounding prose and complete edit travel with that block. The region retains source coordinates and an activation
target for the validated edit. A saved patch without verified source keeps
its original patch coordinates.

The continuation fixture in `forge-diff-view/tests/semantic_display.rs` compares a
321-line addition at extents 128, 256 and 321 with a full render at each
extent. The page renderer visits 321 source rows in total and the full
renderer visits 705. The test also compares serialized block bytes and
checks each resulting frame for equality. This measures the source renderer
only. Embedded Markdown replacements include additional data.

## Views of a comparison

`DiffViewState` holds independent All/Public visibility and Full/Semantic presentation per document, bound to `<leader>v` and `<leader>x`. Source views start Full/All, and PlanReview is Semantic-only and starts Public. `SourceDiffProjection` keeps one exact comparison with separate Full, semantic-heading, and declaration-body cursors. `SourceComparison` matches declarations and classifies raw edits against them.

`SourceDiffProjection` shares completed rows and display group definitions with its successors. Each successor advances its own cursor and detaches retained rows only when it adds a batch or filters a declaration. Switching visibility retains the previous presentation, including its published rows and expansion choices.

`SavedDiffProjection` validates saved patch evidence against complete captured sources, and falls back explicitly to raw rows when evidence is missing or mismatched. Harness resolves those sources from checkpoint storage, never from the current worktree.

Saved diff option changes reuse the loaded file bodies and prepare new cursors for expanded files. A collapsed file keeps its loaded projection and adopts the current options when it opens. Source edits rebase captured byte ranges over sorted prior replacements by carrying the cumulative shift from one selected range to the next. Byte-identical replacements are already satisfied, and conflicting overlaps stop the rebase.

## Compact rows

`DisplayCursor` keeps changed rows, context between grouped edits, and enclosing structural boundaries, and omits ordinary context outside each group. Status and BranchDiff request up to 2,048 source rows, 2 MiB of text, or 131,072 decorations per page, whichever budget runs out first. Other diff consumers use the shared budget of 128 rows and 128 KiB. A single long line always makes progress and is never split. No file size or line count disables expansion.

Forge aligns statements before computing exact edits. Within paired scopes,
unique siblings match by syntax kind and subject. A leading keyword can identify
a statement such as `return` when its entire operand changes. Ordered whole-line
boundaries keep a shared blank line from splitting a matched declaration.
The source cursor reads retained structural decisions. The engine uses
both exact Tree-sitter roots to compare complete units using a histogram diff over
leaf kinds and text. Tokens inside a call that initializes a binding also
carry its call target. For a chained call, the target retains the receiver
and method names but excludes the arguments of calls in the receiver. An edit
to an inner argument therefore changes its tokens, not the whole initializer.
Changing the target prevents a nested callback's
identifiers from matching arguments of the replacement call. A multiline
content replacement keeps separate removed and added rows with the same
statement selection. The presenter distributes substitutions across the new
rows when either statement occupies one line and initializer calls agree.
Exact binding names take priority. When a callback expands or contracts,
a unique match on the callee and callback parameters can pair renamed
bindings. The presenter preserves shared camelCase and snake_case suffixes
and compares punctuation with its enclosing call or field.

In Full / All, **Hide rename references** uses both complete syntax trees
for languages with a registered `rename_profile`. Rust and TypeScript each
provide a binding adapter, and TSX shares TypeScript's. A missing profile
leaves references visible. `forge-syntax` pairs lexical scopes by owner
and matches unchanged names first. Among the remaining declarations it
requires a unique match by kind and definition with the name removed.
Recursive type names and the callback match above can survive an edit.
It resolves each use separately on both sides, distinguishing type, value
and member names. Unknown receivers, ambiguous bindings, shorthand keys,
macro bodies and files with parse errors keep their ordinary diff.

`forge-diff` caches the resolved byte ranges for the exact source pair.
They guide line alignment within each raw hunk. When paired rows use the
same renamed declarations in the same order, the presenter compares the
source between those uses. A row with no remaining change gets context
styling and keeps its Git coordinates. The toggle rebuilds retained pages
without changing the raw edits, selection boundaries or hunk counts.

For statements and declarations, `forge-syntax` walks preceding comment
siblings until it encounters a gap, a different indentation or another node.
Only complete standalone comments qualify. The presenter compares attached
comments independently of a matched statement and at the destination of
a reordered owner. A visible deletion keeps its comment. A collapsed
extraction includes a deleted comment in its source range only when the
original edit contains it or a separate adjacent edit deletes just that run.

In Full / All, `forge-syntax` finds a multiline binding replaced by a call
to a new sibling helper. `forge-diff` requires exclusive edits and
aligns syntax leaves after mapping simple parameters to arguments. Most
content leaves must survive, with complete matching nodes on two distinct
lines on both sides. Ambiguity preserves the ordinary display.
`SourceDiffProjection` retains the result across pages. It substitutes a
selectable `<inline>` at the call and compares moved lines at the helper.
Paired standalone line and single-line block comments compare their wording
in the original byte coordinates, leaving comment delimiters unhighlighted.
The extraction label occupies its own unnumbered text block before the
first attached documentation line or signature. Its arrow aligns with a
one-way gap for the same number of lines. Its arrow, text, background
and per-window focus reuse the gap highlights. It has a navigation link and
no Git target. Blank runs in a helper retain their addition background only between
two rows that still display as additions after matching. The presenter keeps
the original source coordinates for actions. Expansion
belongs to the exact source pair and leaves the helper comparison intact.

The renderer maps leaves back to byte columns in the new
layout. Unchanged tokens can cross line breaks. Comments and string contents
remain significant. Added punctuation receives inline emphasis. Whitespace-only
rows stay neutral unless whole additions or whole deletions bound the blank
run on both sides within one edit. A punctuation-only closer also takes the
whole-line color of a wholly added or removed matching opener, even in a
mixed replacement or when the opener is in another hunk. Standalone delimiters inherit the row background when
their enclosing syntax node is wholly added or removed. When the node retains
content or ownership is unknown, only the changed delimiters get emphasis.
A standalone opener shown struck through gives its matching closer the same
token-only styling, even when the opener and closer fall in different hunks.
The line number capture keeps the filter category even when
`hide_delimiter_changes` suppresses inline emphasis and virtual deletions.
The setting leaves hunk headings, counts and write targets intact.
Rows that mix retained code with inserted or removed content receive a modification
marker and background even if reflow leaves them without an old line number.
Only edits consisting entirely of delimiters and whitespace qualify for
token-only punctuation styling. Raw coordinates
still determine actions on every row.

Semantic and Public projections check both ownership and visibility before
combining the rows. Unavailable trees, unsafe boundaries, formatting-only
edits and exhausted budgets defer to the existing line comparison. The
collapsed file filter uses the same classification as the body.

`forge_diff::line_matching` aligns each raw replacement or adjacent removal
and addition run in a saved patch. It interns words within that run and
indexes removed rows by word. A shared binding, key or call gives extra
weight. Otherwise two distinct words must survive in order. Candidates
need at least two-thirds weighted Dice similarity unless both sides declare
the same unique binding. Prefix and suffix scores
identify pairs shared by every optimal ordered alignment. Indistinguishable
duplicates stay unpaired even if their positions break the tie.

The matcher admits at most 64 rows per side and 16 KiB combined per run.
The source cursor checks raw bytes including line endings before splitting
lines. Saved patches check display text. Neither path needs a syntax parse.
The cursor retains emphasis for the current raw hunk across pages. Saved
patches prepare emphasis when normalizing each demanded hunk.

Only accepted pairs enter the token diff. Identifiers and numbers stay
whole. Plan Review can supply a
known signature pair directly. Exceeding 256 spans discards emphasis for
the whole replacement. Matched rows belong to the modification filter.
Status combines them in Full/All, placing removed text at the matching
new-side byte offset in a gutter chunk. The Status editor projects these
chunks into selectable text while retaining the source blocks for actions.
Full and Semantic views mark syntax-recognized imports for the same local
visibility toggle. When spans are unavailable,
both rows remain accessible. Scoped views using line matching and side-specific review actions
keep separate rows. Raw hunk identities and Git totals stay unchanged.

## Analysis engine

The runtime injects the shared store, syntax service and worker pool into the engine. A snapshot can mix loaded documents and deferred readers. Preparing a comparison validates pair membership without reading files. Analyzing a list of pair ids loads only those pairs. Document scope is the default. Snapshot scope adds a separate relationship search over the requested membership, so including a competing declaration can invalidate a move without changing either local result.

Exact edits establish unchanged anchors. The affected-region pass trims equal UTF-8 prefixes and suffixes and walks the normalized index, jumping to the exclusive end of unchanged subtrees. Structural matching establishes owners, line alignment resolves gaps and token matching records changed spans. Relationship analysis links displaced declarations, renames and extractions. The result exposes original locations, counterpart queries and exact edits independently of the view.

Borrow source text during matching. Display rows and inline deletions that outlive a borrow keep a shared snapshot and a UTF-8 byte range through `SourceText`. Retaining a row keeps its source allocation alive. Derive each range from the snapshot that supplied the slice, since a cached parse can have identical bytes in a different allocation. Synthetic labels and final buffer payloads own their text. Range-only callers skip deletion text entirely.

The trace target `forge::diff::profile` records phase intervals and aggregate rule counts. Each `rule.<stage>.<name>` records evaluations. The `.weight` and `.veto` counters record positive contributions and rejections before conflict resolution. Enable `forge::diff::rule_timing` at trace level alongside the profile target to sample individual rule durations. The default zero duration for these counters means timing was disabled. Compare the same workload with timing off to assess the overhead.

The pipeline in `forge-diff/src/comparison/pipeline.rs` fixes the order of the stages. Each matching directory groups its passes and rules. Add a pass for a new dependency or traversal. Add a rule to an existing pass when it can use the same indexed candidates. For instance, `matching/structural/collection.rs` handles unique keyed entries during reflow. The relationship stage separately handles displaced rows, whole blocks and opt-in cross-document searches. A block can move across raw edits, and its internal line alignment still uses the shared line matcher.

The view cursor reads those decisions for each page. Splitting a replacement changes the visible rows while preserving the edit ids. In `forge-diff-view/src/layout.rs`, `SourceDiffProjection::source_edits` resolves the raw owner of each side. Status uses both owners for a displaced replacement and only the visible side for each split row. A supplied patch only establishes correspondence inside its recorded runs. Saved history uses complete sources only after verifying them. See [Building and testing](../building-and-testing.md) for the profiling drivers.

`ForgeRuntime` owns one `DiffEngine` with four job slots on an `AnalysisPool` of at most four threads. Requests check the cache and join matching in-flight work before reserving a job, and one analysis serves at most 64 waiting callers. Dropping the last waiter removes queued work, while running native work finishes and its result is discarded. Foreground, visible, and speculative queues keep FIFO order, and a foreground consumer promotes matching queued work. Priority never interrupts running code, because the histogram algorithm has no cancellation checkpoint.

Status, saved source diffs, and local walkthroughs ask for declaration matching when both parsed roots identify the exact comparison sources and agree on a grammar with a declaration query. The cache key records the requested matcher and grammar before admission. Only the admitted worker extracts declarations and builds the partition. It pairs unique declaration identities in source order and repeats that process within each paired parent. Each pair contributes its start and end on both sides. Paired statements refine the gaps without crossing declaration boundaries. The worker matches lines independently between those boundaries and skips byte-identical ranges. It checks cancellation between ranges and before publication. If no declarations or statements pair, the same job computes a line diff under the original request key.

The boundaries stop a comparison from treating lines moved between paired declarations as unchanged. Inside a gap between boundaries, the line matcher can still preserve text shared with an unpaired construct. Scoped staging requires every changed row to have unambiguous ownership. A helper that shares preserved context with an old block can require staging the complete raw hunk.

Shutdown drains analyses and repository reads within the two-second host deadline, and reports unfinished work instead of releasing it. Content size and cache-budget exhaustion never reject an explicit analysis.
