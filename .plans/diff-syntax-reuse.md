# Reuse syntax analysis in Forge diffs

Reduce cold first-page latency for large diffs in `:ForgeStatus` and other views using `forge-diff`. Preserve matching decisions, raw edit identities and navigation coordinates. The immediate question is how much repeated Tree-sitter work we can avoid using cheap text checks and facts from the existing normalization pass. Cross-file moves and [Call Diff](call-diff.md) are longer-term consumers.

This is an investigation handoff. The proposed optimizations below have not been implemented or benchmarked.

## Current flow

For an ordinary two-sided syntax-aware comparison, Forge reuses both parsed trees and normalized units. Several rules still search the original trees independently. Paths below are relative to [the Rust crates](../nvim/rust/forge/crates/).

```text
Old and new source versions
  |
  v
Cached ParsedSource per version
  |
  +-- Exact diff and syntax anchors -> raw hunks
  |
  +-- Affected regions -> trim common prefixes and suffixes
  |     |
  |     +-- units() -> build and cache a flat preorder array per source
  |     +-- Scan sorted gaps, skip unchanged subtrees via subtree_end
  |     +-- Reopen relevant scopes, competing bindings and references
  |
  +-- Structural matching -> reuse affected units
  |     +-- Reflow -> search trees again and collect leaf tokens
  |
  +-- Line matching -> score text, then supplement accepted pairs
  |     +-- Fields and closing delimiters -> search trees again
  |
  +-- Token refinement and expression resolution
  |
  +-- Relationships -> reuse normalized siblings and owners
  |     +-- Block delimiter partners -> search trees again
  |
  v
Cached comparison -> forge-diff-view pages -> Neovim
```

See [the pipeline](../nvim/rust/forge/crates/forge-diff/src/comparison/pipeline.rs), [affected regions](../nvim/rust/forge/crates/forge-diff/src/comparison/affected.rs) and [normalization](../nvim/rust/forge/crates/forge-syntax/src/syntax/normalized.rs). The gap scan prunes **after** normalization. On a cache miss, normalization already walks both trees with a cursor, skipping descent into literals, comments and damaged nodes. Each emitted unit records its kind, role, parent index, byte range, optional subject and exclusive subtree end. Some rules need more precise grammar evidence than this array retains.

The repeated field lookups predate the recent performance work. Commit `95ba43f98` introduced the per-row root searches on December 16. Commit `17866efeb` added the affected-unit scan on December 17. Commit `d8c26165a` on December 19 made normalization cheaper with precompiled tables and switched anchor discovery and cross-document fallback to syntax views. It retained the normalized array for affected regions and left the field rule unchanged. Whole-file additions and deletions now skip ordinary local matching.

In [Tree-sitter 0.27.0](https://github.com/tree-sitter/tree-sitter/blob/v0.27.0/lib/src/node.c#L547-L558), even a parent lookup searches from the root. Sibling navigation can trigger another parent lookup. Caching byte offsets alone may miss most of the cost if requests touch distinct positions.

## Baseline and uncertainty

The previous profiling session reported these timings for the debug executable on `nvim/lua/forge/tests/fixtures/protocol/review-commit-semantic.json` with 28,178 old lines, 24,722 new lines and 2,311 Forge hunks. Cold first-page time fell from 1,805 ms to 616 ms after lazy context and then 452.54 ms after the syntax changes. Page two took 6.83–8.03 ms, reopening in a new document took 25.43–26.62 ms and `diff-examples.md` took 28.44–31.23 ms cold.

| Stage | Reported time | Interpretation |
| --- | ---: | --- |
| Parsing | ~42 ms wall | Parallel large rewrite |
| Exact comparison | 9.83 ms | Includes anchor discovery |
| Affected regions | 47.30 ms | Includes 42 ms normalizing 179,494 units across both files |
| Structural matching | 69.38 ms | Includes 51.55 ms reflow with zero accepted matches |
| Line matching | 123.15 ms | Features and candidate scoring account for 9.32 ms |
| Token refinement stage | 14.70 ms | Separate from reflow's own token collection |
| Relationships | 57.13 ms | Includes 29.08 ms for blocks |
| Page rendering and Git/Status setup | ~84 ms | Estimated combined overhead |

The **113.83 ms remainder** in line matching includes alignment and other work. No direct measurement attributes all of it to field lookups. Likewise, the reflow timer includes reordered-field checks and early exits. Zero matches does not tell us how many units were tokenized. These figures are stage totals, not projected savings.

## First experiments

Make each change separately measurable. Keep whole-tree normalization for now. Revisit regional normalization after measuring large files with small edits.

1. **Measure the missing costs.** Use the existing profiling sink to separate line alignment, field and bare-value lookups, closing anchors, signature tails, reflow discovery, leaf collection and block delimiter searches. Count eligible rows, lookups, surviving candidates and tokens. Aggregate counts to avoid timing every node individually. Check the existing `line.alignment` measurement first.
2. **Filter candidates before field lookup.** In [source_pairs](../nvim/rust/forge/crates/forge-diff/src/intraline.rs), ordinary line alignment runs first. A supplemental rule checks whether a bare value gained or lost a field name. For each direction, try stripping the opposite row's leading-trimmed text as a suffix of the potential field row. The remaining prefix must end in a colon after trimming trailing whitespace. Only then ask syntax for the actual value column, kind and end row. Verify the exact suffix again at that column. Preserve duplicate candidates, ambiguity rejection, ordering and multiline closing-row checks. A colon inside a quoted key or value cannot establish the separator by itself.
3. **Delay reflow token collection.** Split [unit discovery](../nvim/rust/forge/crates/forge-syntax/src/syntax/diff.rs) from leaf collection. Check [structural matching](../nvim/rust/forge/crates/forge-diff/src/matching/structural/mod.rs) for all consumers, including anonymous expression wrapping, unique subjects, callback renames and the single-line `expression_partner` fallback. Preserve whole-hunk rejection for invalid syntax, partial units and multiline literals.
4. **Reuse facts where measurements justify it.** Compare the surviving lookups against existing unit ranges and parent indexes. If needed, record sparse field/value or delimiter facts during the existing cursor traversal, or process sorted lookup requests together with an ancestor stack. Measure added memory and normalization time. A field's end byte alone cannot prove delimiter ownership. Preserve syntax checks for ambiguous or damaged input.

For the field rule, the first example needs syntax verification. In the second, ordinary alignment can still pair the two fields and highlight the changed digit.

```md
- 100,
+ "timeout": 100,

- "timeout": 100,
+ "timeout": 200,
```

A separate static analysis of the staged fixture using Git histogram diff found 2,856 hunks, of which 1,597 met the existing two-sided size limits. The median larger side was six rows. Only 985 of 17,894 eligible rows passed the suffix check, all with an opening brace. That suggests 94.5% fewer field probes on **Git's partition**. Measure Forge's own partition before drawing timing conclusions. Start with borrowed string scans given the existing 64-row limit per side. Consider indexing only if scans are costly.

## Verification and future work

Compare cold, cached, incremental and second-page timings on the same source revisions. Include large sparse edits, the JSON rewrite, Markdown and source with successful reflows. Verify matching decisions and rendered output for repeated keys, quoted colons, nested delimiters, malformed syntax, moves and split views. Preserve cancellation, cache accounting and repeated `ParsedSource::units()` calls sharing the same Arc. Relationship resolution depends on local decisions before paging.

The earlier session used `~/.gemini/antigravity-cli/brain/3fbc39aa-ba55-42c2-9f14-1ca971fe2e90/scratch/bench_both.ps1` against `nvim/rust/forge/target/debug/forge.exe`. It reads the live Git comparison and warms the host with other files first. Check fixture revisions and protocol compatibility before comparing numbers. Use configured Forge checks for validation and report any unavailable measurements.

Keep cross-file matching opt-in. [Snapshot assembly](../nvim/rust/forge/crates/forge-diff/src/comparison/store.rs) already combines local results before [cross-document matching](../nvim/rust/forge/crates/forge-diff/src/relationships/cross_document.rs). For edited moves, consider fingerprints of unmatched declarations to find candidates, then verify syntax and reject ambiguity. Keep call occurrences lazy and resolve them separately against each snapshot's imports and scopes. Use confirmed function matches when comparing edges so a move or rename alone does not appear to change call flow. Ordinary file expansion should remain independent of graph analysis.
