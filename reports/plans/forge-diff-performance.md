# Forge Status and diff performance

## Problem

Opening `:ForgeStatus`, filling in the per-file `+/-` counts, and expanding a file have different costs. Measure them separately. The next step for counts is to time a cold page and a cached page. For expansion, measure the individual syntax lookups before changing normalization.

The December 2026 profile used `target/debug/forge.exe` and [review-commit-semantic.json](../nvim/lua/forge/tests/fixtures/protocol/review-commit-semantic.json) with 28,178 old lines, 24,722 new lines and 2,311 Forge hunks. Preserve both revisions when comparing runs. The local benchmark at `~/.gemini/antigravity-cli/brain/3fbc39aa-ba55-42c2-9f14-1ca971fe2e90/scratch/bench_both.ps1` depends on the current Status changes. It warms up other files, then measures file expansion. It does not issue the separate `line_counts` request.

Previous runs reported 1,805 ms for the first JSON page, 616 ms after deferring context and 453 ms after syntax changes. Page two took 7–8 ms, a new document with cached analysis took 25–27 ms, and the first page of `diff-examples.md` took 28–31 ms. These are historical results. No new benchmarks or implementation changes accompanied this investigation.

## Goals and scope

Keep the file list responsive in large changesets. Preserve exact header counts, matching decisions, source coordinates and raw hunks used for Git actions. Compare cold, cached, incremental and paged requests, including small edits in large files. Record retained memory alongside latency when adding cached facts.

## Collapsed file counts

Commit `932de5ba2` introduced lazy counts. The [Status service](../nvim/rust/forge/crates/forge-git-status/src/service.rs) opens the main list with `observe_inventory`, which skips calculating counts. The following describes ordinary unfiltered Status.

1. [Lua](../nvim/lua/forge/status.lua) prioritizes visible diff bodies. When none need work, [the count scheduler](../nvim/lua/forge/views/status/line_counts.lua) scans from the cursor through 100 physical buffer rows ahead. It selects missing counts from a page of 100 files in display order. These are two separate limits.
2. Lua sends one page at a time. After each reply it redraws the headers and checks the current cursor again. A large jump skips intervening pages. A slow file can delay the entire response.
3. Rust validates file generations and calls [count_headers](../nvim/rust/forge/crates/forge-git/src/repository.rs). The [statistics collector](../nvim/rust/forge/crates/forge-git/src/snapshot/stats.rs) checks cached counts against Git inputs and worktree metadata. On a miss it loads HEAD versus index for staged changes or index versus converted worktree content for unstaged changes.
4. This request passes no full analysis store to [count_changes](../nvim/rust/forge/crates/forge-diff/src/single.rs). [compute_counts](../nvim/rust/forge/crates/forge-diff/src/raw.rs) handles equal inputs and empty sides directly. Otherwise it interns lines, computes a Histogram diff, applies line postprocessing and sums both sides of the hunks. It skips Tree-sitter and semantic matching. The count cache can spare later reads, but this request does not retain an expanded comparison.

**First experiment.** Measure time to first visible counts and whole-page completion. Separate cache hits, Git reads, worktree conversion and diff CPU. Lua records `status.line_counts`. The collector tracks detailed timing, but `count_headers` currently discards its timing result. The 9.83 ms exact-diff measurement from expansion is not a count benchmark.

Keep cursor paging. Compare the current implementation with [gix-imara-diff](https://docs.rs/gix-imara-diff/latest/gix_imara_diff/) 0.2.5's `count_additions()` and `count_removals()` directly after computing the diff. They sum line flags and still require comparing the inputs. Verify count parity before skipping postprocessing, especially for repeated lines, shifted blocks, CRLF and final newlines. If reads dominate, investigate smaller replies before adding parallelism.

## Expanded file diffs

The first page shows 128 rows. The engine makes matching decisions before paging because later relationships need to know which rows earlier passes claimed. Diff emphasis and Tree-sitter syntax coloring are separate work.

For two nonempty sources, [the pipeline](../nvim/rust/forge/crates/forge-diff/src/comparison/pipeline.rs) computes exact edits. [Affected-region discovery](../nvim/rust/forge/crates/forge-diff/src/comparison/affected.rs) obtains cached whole-file normalized units, then skips unaffected subtrees and reopens relevant dependencies. The profile attributed 42 ms to building 179,494 units and 5.3 ms to selecting affected regions. Some matchers independently revisit Tree-sitter.

Commit `95ba43f98` introduced per-row field lookups. They predate the normalized diff engine in `17866efeb`. Commit `d8c26165a` changed normalization and migrated anchor and cross-document traversal to syntax views. It left the field lookup loop intact.

Investigate in this order, measuring after each change.

1. **Line matching, 123 ms total.** Instrument alignment, field lookups, closers and signature tails separately. The 114 ms remaining after subtracting features and candidate scoring includes other work. Its attribution to tree walks is unverified.
2. **Filter field candidates before syntax lookup.** In [source_pairs](../nvim/rust/forge/crates/forge-diff/src/intraline.rs), check whether a named line ends with an opposite row stripped of leading whitespace and whether the preceding text ends in a colon after trimming. Then let syntax verify the actual column, kind and multiline closer. Preserve duplicates and ambiguity checks. A change from `100` to `"timeout": 100` qualifies. Changing the value of an existing `timeout` field still goes through ordinary line matching.
3. **Structural reflow, 52 ms total.** Measure how many hunks reach [leaf collection](../nvim/rust/forge/crates/forge-syntax/src/syntax/diff.rs). Zero accepted reflows does not prove all hunks tokenized. Discover unit extents and identities first, then collect tokens for viable pairs, wrapped expressions and [expression_partner](../nvim/rust/forge/crates/forge-diff/src/matching/structural/mod.rs). Preserve rejection of incomplete or malformed input.
4. **Block relationships, 29 ms total.** Profile [delimiter matching](../nvim/rust/forge/crates/forge-diff/src/relationships/blocks.rs). In [Tree-sitter 0.27.0](https://github.com/tree-sitter/tree-sitter/blob/v0.27.0/lib/src/node.c#L547-L558), parent lookup starts at the root and sibling navigation can invoke it. Consider a cursor with an ancestor stack or sparse facts collected during the existing walk. A field's end position alone does not prove delimiter ownership.

The field prefilter estimate came from Git Histogram's 2,856 hunks, which differ from Forge's 2,311. Of 17,894 eligible rows, 985 passed the text check. All surviving suffixes were opening braces. The estimated 94.5% reduction applies only to potential field lookups. Start with a borrowed-string scan given the existing 64-row limit per side and verify against Forge's actual hunks.

## Tradeoffs and future work

Keep [cached normalized units](../nvim/rust/forge/crates/forge-syntax/src/syntax/tree.rs) and their shared Arc identity for now. Consider pruning before normalization if small edits in large files still spend significant time there. Unchanged siblings can veto duplicate matches, and changed bindings can affect unchanged references. Preserve both behaviors.

For [Call Diff](call-diff.md), extend the existing opt-in [cross-document matcher](../nvim/rust/forge/crates/forge-diff/src/relationships/cross_document.rs). Match unresolved declarations across selected files, verify structural fingerprint candidates and leave ambiguous moves unresolved. Reuse function correspondence when comparing call edges so a move or rename alone does not imply changed call flow. Extract call sites on demand and resolve imports separately in each snapshot, including unchanged callers whose bindings changed. Keep this work off the ordinary Status opening and expansion paths.
