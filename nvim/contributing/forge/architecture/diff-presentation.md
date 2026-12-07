# Diff presentation and analysis

Each view that rendered its own diffs would disagree about hunks, gutters, and folds, and a slow comparison could stall the editor. `forge-diff` therefore owns one presenter for every view and one bounded analysis engine, and neither one rejects a file for its size.

[Buffers and rendering](buffers-and-rendering.md) covers publication.

Check configuration approvals adapt host-authored field diffs and helper source diffs through `forge.render.diff_component`. The shared picker accepts styled child content beneath expandable section rows, preserving diff spans through wrapping and scrolling. Approval controls remain owned by the permission picker; expanding a section never submits a decision.

## Shared presenter

`forge-diff::presentation::DiffPresenter` owns file and hunk headings, row styling, gutter widths, and fold boundaries for Status, PlanReview, PR and commit reviews, walkthroughs, and Harness change trees. Consumers supply rows, block identities, and domain targets, and the presenter never mutates repositories. It sizes gutters from the whole display group so chunks of one hunk stay aligned.

Plan Review and PR Review fit file headings to the width of the owning view. The formatter reserves cells for the change label and counts, then keeps the longest path suffix made of whole components. In an exceptionally narrow view, counts and then the label yield to the filename. Status applies the same rule in its Lua renderer after resolving the display path relative to the opening directory. These projections leave the paths used by staging, navigation, and review actions unchanged.

Removed rows use the old source's highlights. Added and context rows use the new source's highlights. The presenter preserves each capture's language and query priority and restores Tree-sitter's capture order after looking up a row. At equal priority, nested tokens can therefore supply their own foreground inside a highlighted declaration.

## Views of a comparison

`DiffViewState` holds independent All/Public visibility and Full/Semantic presentation per document, bound to `ov` and `ox`. Source views start Full/All, and PlanReview is Semantic-only and starts Public. `SourceDiffProjection` keeps one exact comparison with separate Full, semantic-heading, and declaration-body cursors. `SourceComparison` matches declarations and classifies raw edits against them.

`SourceDiffProjection` shares completed rows and display group definitions with its successors. Each successor advances its own cursor and detaches retained rows only when it adds a batch or filters a declaration. Switching visibility retains the previous presentation, including its published rows and expansion choices.

`SavedDiffProjection` validates saved patch evidence against complete captured sources, and falls back explicitly to raw rows when evidence is missing or mismatched. Harness resolves those sources from checkpoint storage, never from the current worktree.

Saved diff option changes reuse the loaded file bodies and prepare new cursors for expanded files. A collapsed file keeps its loaded projection and adopts the current options when it opens. Source edits rebase captured byte ranges over sorted prior replacements by carrying the cumulative shift from one selected range to the next. Byte-identical replacements are already satisfied, and conflicting overlaps stop the rebase.

## Compact rows

`DisplayCursor` keeps changed rows, context between grouped edits, and enclosing structural boundaries, and omits ordinary context outside each group. Each delivery targets 256 source rows and 128 KiB of text, but a single long line always makes progress and is never split. No file size or line count disables expansion.

Intraline emphasis compares at most 64 paired lines, 16 KiB, and 256 spans per replacement. Larger or unpaired replacements fall back to base added and removed styles.

## Analysis engine

`ForgeRuntime` owns one `DiffEngine` with four job slots on an `AnalysisPool` of at most four threads. Requests check the cache and join matching in-flight work before reserving a job, and one analysis serves at most 64 waiting callers. Dropping the last waiter removes queued work, while running native work finishes and its result is discarded. Foreground, visible, and speculative queues keep FIFO order, and a foreground consumer promotes matching queued work. Priority never interrupts running code, because the histogram algorithm has no cancellation checkpoint.

Status, saved source diffs, and local walkthroughs ask for declaration matching when both syntax handles identify the exact comparison sources and agree on a grammar with a declaration query. The cache key records the requested matcher and grammar before admission. Only the admitted worker extracts declarations and builds the partition. It pairs unique declaration identities in source order and repeats that process within each paired parent. Each pair contributes its start and end on both sides. The worker matches lines independently between those boundaries and skips byte-identical ranges. It checks cancellation between ranges and before publication. If no declarations pair, the same job computes a line diff under the original request key.

The boundaries stop a comparison from treating lines moved between paired declarations as unchanged. Inside a gap between boundaries, the line matcher can still preserve text shared with an unpaired construct. Scoped staging requires every changed row to have unambiguous ownership. A helper that shares preserved context with an old block can require staging the complete raw hunk.

Shutdown drains analyses and repository reads within the two-second host deadline, and reports unfinished work instead of releasing it. Content size and cache-budget exhaustion never reject an explicit analysis.
