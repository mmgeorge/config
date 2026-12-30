# Diff presentation and analysis

Forge uses one comparison engine for source files, Git changes, reviews and saved edits. Every comparison needs an exact account of the bytes that changed. Readers also need to recognize code that survived a move, rename or reflow. Forge keeps the exact edits alongside the evidence for those relationships so a display choice cannot change what a Git action writes.

## Analysis engine

`forge-diff` accepts a loaded document pair or two snapshots with an explicit list of pairs. A list of files can open before any file is parsed. The engine validates the requested membership before reading sources. A single pair goes directly to local analysis. A snapshot request reuses local comparisons and maps their results to the caller's document identities.

The engine shares work for matching requests through the worker pool and cache. By default each pair stands alone. A caller can request matching across selected pairs, where a competing candidate may invalidate a proposed match. [Comparison requests](../../rust/crates/forge-diff/src/comparison/mod.rs) · [Shared work](../../rust/crates/forge-diff/src/engine.rs)

The engine narrows matching to the changed regions and relevant surrounding scopes. Structural matching identifies owners, line matching aligns gaps and token matching locates changes within rows. Relationship analysis can connect displaced blocks, renames and extracted code across separate raw edits.

Markdown queries distinguish prose, headings, table headers, rows and fenced code. Forge compares corresponding fenced examples and Rust documentation lines as local document pairs on the current worker. Each child records the original line and byte column after stripping indentation or documentation markers. Only matching hunk boundaries contribute inline changes back to the parent. The parent file still owns every raw edit and Git action.

Fenced code shares the ordinary comparison cache. Rust documentation uses Markdown syntax but interprets unlabeled examples as Rust, so its comparison cannot share the result for standalone Markdown with the same bytes. Unknown fence languages and incompatible boundaries leave the parent comparison in place.

## Suggestion previews

Markdown identifies the target, resolves the original text from a supplied buffer or a file inside the workspace, and derives the language from the edit path. It uses the shared comparison engine and Diff View pager to render the proposed change. Markdown retains partial previews. A continuation must match the previous generation, extent and edit. Publishing the next page consumes its parent so two requests cannot advance the same preview independently. [Suggestion previews](../../rust/crates/forge-markdown/src/suggestion/preview.rs) · [Comparison pager](../../rust/crates/forge-diff-view/src/view/paging.rs)

Diff views and walkthroughs derive source anchors from the same hunk and row coordinates. A gap has no source anchor.

## Source alignment

`forge-syntax` supplies syntax facts for both sides. The engine uses them when the parsed roots belong to the exact source versions, agree on a grammar and provide declaration or normalized unit queries. Display-only inputs use line matching.

Paired declarations partition the comparison so identical lines in different functions cannot silently match across their boundaries. Without declaration queries, unique named units within paired owners can supply boundaries. Ambiguous or unusable syntax leaves the affected text to the line matcher. The cache distinguishes syntax requests from explicit line comparisons.

## Views of a comparison

Source views highlight renamed references by default. When a reader enables **Hide rename references**, the view can suppress a repeated rename if both uses resolve to paired declarations. A shorthand object property also defines a key, so a change to that token stays visible. The view keeps the original edits available for splitting and staging.

`forge-diff-view` shows the same comparison in source order or a semantic hierarchy. Visibility controls which edits qualify. Presentation controls how the surviving edits appear. Context can explain an edit without bringing a filtered edit back into the result.

Source and captured comparisons each page through their own cursor. The owning document checks node generation and input sequence before installing an expansion, so a completed read cannot reopen a fold after a newer close request. Review builds its viewed and unviewed sections from prepared file placements and keeps the ordering of the original listing. [Expansion state](../../rust/crates/forge-diff-view/src/view/expansion.rs) · [Review sections](../../rust/crates/forge-diff-view/src/view/grouping.rs)

Saved comparisons use captured sources when they agree with the recorded patch. If that evidence is incomplete or inconsistent, the view preserves the patch's original rows and coordinates. This keeps historical comparisons independent of later worktree changes.

In structural context mode, an edit to a standalone comment, attribute or decorator can also show the following declaration or statement. Language queries mark these nodes with `@context.leading`. Forge follows adjacent siblings at the same indentation, stops at a blank line and includes the target's opening row. `@context.parameters` extends that row through multiline parameters. `@context.wrapper` identifies a modifier list that groups annotations inside a declaration.

Only visible edits request context. Forward rows share the same unchanged source coordinates as enclosing context, so a declaration requested by both an attribute edit and a body edit appears once. Forward rows do not establish a new enclosing scope or trigger another search.

The streaming cursor records the first source line still available for context. A line that closes a parameter list and opens a function body can appear after the first edit or before the next, but only once across pages. Each filtered hunk keeps its own context selection so a hidden hunk cannot reuse another hunk’s rows.

## Compact rows

Source views start with structural matching enabled. A reader can select line matching in Status and BranchDiff. Either matcher can supply inline replacements. When a timeline entry has only a patch, the engine pairs lines within each replacement run and retains removed fragments for the presenter. The presenter combines those pairs while counting the original additions and deletions.

The display groups nearby changes and keeps enough surrounding structure to show their owners. In a combined replacement the revised text forms the row. Removed fragments appear at their corresponding positions with strikethrough. Added spans carry separate emphasis. The row retains both source coordinates even when the two sides belong to different raw edits.

Splitting a replacement exposes the old and new text separately. Backgrounds mark changed tokens. A removed wrapper can retain strikethrough when syntax confirms that its enclosed text survived. Whole deleted rows use deletion styling without inferred token marks.

## Shared presenter

The presenter supplies headings, gutters, styling, folds and action targets to [Status](status.md), reviews and the [timeline](timeline.md). Source ranges use UTF-8 byte offsets into the owning snapshot. Rows and inline removals can retain a shared slice after matching finishes. The presenter maps those ranges to display positions after inserting decorations.

### Editor selection

For navigation, the host supplies a file path and a source position. Saved and review rows include their source byte length so the editor can subtract display padding. The shared editor jump opens the working file at the closest available position and records the view to return to. Navigation does not require the working text to match a captured version. Write actions still validate the original edit targets.

The editor resolves a selection through row metadata. A combined modification can address both original edits, while each split row addresses its own side. An expanded heading can group several raw hunks. Only their original identities authorize actions. Context controls have no edit target.

## Expansion and continuation

A view cursor retains the comparison and advances through it in pages. Expanding a gap reveals captured context without changing the raw edits. Splitting a row changes the visible layout without advancing the cursor. A continuation can extend the last hunk while keeping its heading and earlier rows.

The document owner checks the generation and sequence before publishing prepared content. If the user changes the view while work is pending, an obsolete page cannot replace the new view. [Buffers and rendering](buffers-and-rendering.md) covers publication in Neovim.
