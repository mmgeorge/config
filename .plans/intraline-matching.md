# Pair similar lines before highlighting changed text

**Call a line modified when the reviewer can identify what stayed the same and which earlier line it came from.** A plausible resemblance answers only the first question. If two earlier lines explain the edit equally well, keep the deletion and addition visible without implying a correspondence.

Consider a change to ticket processing. The author removes the gate operations and changes the destination.

```diff
-unlock_gate()
-stamp_ticket("east")
-close_gate()
+stamp_ticket("west")
```

A reviewer should see one edited call and two deletions. Only one old line calls `stamp_ticket`. The raw diff still contains three deletions and one addition. Those counts answer a different question about the patch Git applies.

## What counts as evidence

A modification is a hypothesis about continuity within one replacement. It makes no claim about author intent, runtime behavior or symbol resolution. Three decisions have different consequences.

1. **Which lines correspond?** Look for a shared subject, such as a binding, property key or qualified call, and enough common content to explain the change as an edit. Compare against the other possible partners on both sides. Either side may stay unmatched.
2. **Which bytes changed?** Compare the original text of accepted pairs. A changed operator, argument, space or delimiter can be the entire edit even though it offers little evidence for choosing the pair.
3. **How should the view present it?** A pair can guide emphasis while both rows remain visible. A single `~` row also has to explain what disappeared and preserve access to both sources.

A false pairing directs attention to a fictitious edit. A missed pairing leaves a readable red and green diff. Favor precision, then recover more real modifications at that precision. Equal line counts, proximity, matching indentation and the need to fill a gap provide no independent evidence. Order constrains the answer. It cannot establish identity by itself.

## Scope and success criteria

**First change.** Return accepted old and new row indices separately from inline spans. Apply spans to the existing source and saved patch rows. Recover the shifted and unequal cases below, suppress ambiguous pairs, and preserve unrelated confident matches in the same run. Keep row order, text, gutters, filters, counts, raw hunk IDs, navigation and staging unchanged. Do no matching to open an ordinary file list.

**Follow-up.** Use the same pairs to recognize modified lines in Full view. Measure how many correct modifications become detectable in the first change, before changing what the editor hides or combines. Keep Semantic declaration classification independent.

Measure precision (correct pairs divided by proposed pairs) and recall (correct pairs divided by labeled edits). An incorrect partner can produce both a false positive and a missed edit. Counting `~` markers alone would reward pairing unrelated statements.

## Matching a replacement

The matcher in [forge-diff](../nvim/rust/forge/crates/forge-diff/src/intraline.rs) takes two ordered slices of display text. It returns a strictly increasing sequence of zero-based `(old_index, new_index)` pairs relative to this run. Each index occurs at most once. An admitted run with no convincing correspondence has an empty alignment. A rejected run carries the existing fallback reason. Neither outcome removes rows.

Keep the alignment usable without computing any character differences. The emphasis pass takes the accepted pairs and fills separate old and new span lists indexed by each side's original row. An unmatched row has no spans. An accepted row can also have no spans, for example on the old side of `send(x)` becoming `send(x, y)`. Never infer pairing from span presence.

### Bound the work before scoring

For source, use one raw zero-context hunk. For a saved patch, use a contiguous removal run immediately followed by additions inside one hunk. Never match across context, hunk boundaries or adjacent groups joined for display. Page boundaries and visibility filters do not redefine the run.

Skip one-sided runs. Apply the existing line allowance independently to both sides, so the default admits up to 64 by 64 candidate pairs. Keep the 16 KiB combined input allowance, invalid-line checks and 256 output spans per run. Honor smaller policy values. Check sizes before allocating token or score storage. Preserve the source cursor's early byte check, which includes line endings, and the patch path's check on display text. Expect identical decisions for the same admitted rows. Record the existing admission difference at the byte boundary in a regression case.

### Score the surviving content

Start with a language-independent prototype. Tokenize each line once, retaining exact, case-sensitive word and number tokens, including underscores and Unicode letters. Keep words inside quotes available for comparison. Use punctuation to recognize simple shapes such as a key before a colon, a binding before an assignment, or a qualified name before an opening parenthesis. Only recognize a role when the shape is unambiguous. A shared method name such as `save` in `left.save(x)` and `right.save(x)` is insufficient.

Evaluate this starting rule against reviewed examples.

- Give each word or number one unit of weight. Add one feature of weight one for each recognized subject, keyed by role and full spelling. Ignore whitespace and standalone punctuation for scoring. Require either a shared subject or at least two distinct shared content tokens in the same order. For simple assignments, keyed fields and standalone calls, reject conflicting subjects in the same role. This deliberately misses some renames.
- Compute weighted Dice similarity, twice the shared weight divided by the total weight of both lines. Count each token occurrence at most once per side. Use a multiset intersection of interned tokens for overlap. An empty denominator gives no candidate.
- Start with a floor of two thirds. For `stamp_ticket("east")` and `stamp_ticket("west")`, the name and call role match, the argument differs, and the score is `2 × 2 / (3 + 3) = 2/3`. Use fixed-point scores and compare the floor before rounding.

Allow unique exact display-text matches to constrain order, then omit them from the returned modifications. A whitespace-only edit to an identifiable statement can still qualify. Blank lines and bare braces cannot. A short rename with no surviving subject may go unpaired. Measure these misses explicitly.

Use the same lexical evidence in both paths initially. [Saved patch demand](../nvim/rust/forge/crates/forge-diff-view/src/saved_projection.rs) prepares rows before requesting syntax. Depending on an available Tree-sitter capture would let identical text change partners as highlighting arrives. Evaluate richer roles only if both paths can supply equivalent evidence without a new parse or a later rematch.

### Choose pairs in order and reject ambiguity

Use a weighted longest common subsequence over the candidate grid. Skipping either line earns zero. Pairing earns the eligible score and consumes both lines. For each prefix take the best of skipping the old row, skipping the new row, or extending the preceding diagonal with an eligible pair. This lets a stronger later candidate beat a weaker early one. Never prefer an equal index or the first path visited.

Compute the best prefix and suffix scores. For each old row, evaluate every way an alignment can consume it. Each choice has a best complete score equal to the best prefix before the choice, its own reward, and the best suffix after it. Include skipping the row at every new-side position. Accept a partner only if excluding that pair lowers the best complete score. Thus every optimal alignment contains it. Multiple orders of skipping unrelated rows are harmless. Tied crossing pairs disappear while a common pair elsewhere survives.

Keep duplicate candidates in the grid. After alignment, withhold any pair whose old or new row has an indistinguishable competitor for the same partner. Compare token and role sequences for this check. Even a unique optimal path can pair two identical old calls with two identical new calls purely by order. Do not rerun the search after withholding a pair. Removing strong but ambiguous candidates could promote an unrelated third line by elimination.

The score loss from excluding a pair measures how much worse the next explanation is. Start by rejecting ties. Compare a positive minimum margin on labeled near-ties before settling the rule. A tiny lead can reflect tokenization noise.

For `m` old and `n` new rows the alignment needs two score grids and linear passes over their cells. At the default limit there are 4,096 candidate cells plus boundary entries. Token work is separate. Precompute token counts and positions once per row, then compare candidates by scanning their token lists with indexed lookups. Avoid a nested edit-distance matrix over every candidate's characters. Run the existing Histogram character diff only for accepted pairs and translate its character offsets to half-open UTF-8 byte ranges on the original display strings.

### Integrate at the existing callers

Three callers need to distinguish matching from emphasis.

- [DisplayCursor::row_emphasis](../nvim/rust/forge/crates/forge-diff/src/display.rs#L868) rejects unequal counts before calling the matcher. Admit both side lengths, keep the result cached by raw hunk ID across pages, and look up each side by its own hunk-relative offset. Preserve the per-row decoration fallback.
- [patch_emphasis](../nvim/rust/forge/crates/forge-diff/src/intraline.rs#L51) also rejects unequal runs. Scatter both sides to their own patch offsets. [patch_rows](../nvim/rust/forge/crates/forge-diff-view/src/presentation.rs#L539) must preserve the supplied row order and coordinates. A demanded saved hunk can contain many runs even when the first page is short.
- [Plan Review signature rows](../nvim/rust/forge/crates/forge-plan-review/src/design_review.rs#L1676) already have a partner from [declaration alignment](../nvim/rust/forge/crates/forge-diff/src/declaration_change.rs). Pass that known pair directly to the same bounded character comparison. Preserve the existing signature marker and new-side spans even when lexical inference alone would abstain.

On span overflow discard the entire run's emphasis as today. Keep the accepted pairs independent of that failure. A decoration budget, collapsed fold or later syntax highlight must never change which lines correspond.

## From accepted pairs to modified lines

Today [Full row styling](../nvim/rust/forge/crates/forge-diff-view/src/presentation.rs#L181) follows the raw row kind. [Semantic headings](../nvim/rust/forge/crates/forge-diff-view/src/source_view.rs#L394) already treat a declaration present on both sides as modified, even for a body-only edit. Changing the matcher alone adds no yellow rows. The separate, opt-in [Lua compactor](../nvim/lua/forge/render/intraline_diff.lua) handles balanced groups with a single inserted or removed middle segment. Do not add a second inference algorithm there.

For Full view, count each accepted, text-changing pair once as a logical modification. With `d` deletions, `a` additions and `p` such pairs, the logical breakdown is `d − p` removals, `a − p` additions and `p` modifications. The ticket example becomes two removals and one modification. Keep Git statistics and patch operations on the original counts.

**Recognition and compaction should have separate criteria.** For a pure insertion, the new text can show the entire edit. For a pure deletion, the old text can. For `4` becoming `8`, displaying only the new text loses the old value. Prefer retaining both texts for substitutions until a compact presentation can show the removed value and preserve side-specific actions. Keep both coordinates and raw backing rows for every logical pair. Never synthesize a source line that a reviewer could accidentally copy or stage.

A change to Full markers must ship with matching filter behavior. [SourceFilters::full_counts](../nvim/rust/forge/crates/forge-diff-view/src/source_filter.rs#L38) can currently exclude a file when additions and deletions are hidden. With modifications enabled, a mixed file could contain the only visible edit. If only modifications are hidden and every edit pairs, raw counts could keep an empty file visible. Return an undecided result whenever counts cannot prove membership. Use the same alignment without character diffing in [source membership](../nvim/rust/forge/crates/forge-diff-view/src/source_filter.rs#L50) for those filtered requests. Keep ordinary file listing lazy. Make [editor filtering](../nvim/lua/forge/diff_filters.lua) treat both halves as one category, even across pages. Verify collapsed and expanded results agree under every combination of the three category filters.

## Alternatives and prior art

The strategies differ in how much evidence they consider before choosing a partner.

| Strategy | Strength | Failure to guard against |
| --- | --- | --- |
| Positional pairing | No candidate search | An insertion and a deletion can shift every intervening match |
| First acceptable partner | Can skip gaps and stop searching early | A weak early match consumes the best partner of a later line |
| Maximum character overlap | Rewards small edits inside words | Common syntax can outweigh the identity of a short statement |
| Ordered token alignment | Compares competing explanations across a run | Misses rewrites, moves and some short renames |

[Neovim's line matcher](https://github.com/neovim/neovim/blob/7e9015fecb4c65f84645f0257dbb8bab7b80effd/src/nvim/linematch.c#L81-L203) scores ordered character matches and explores alignment paths. Its [diff options](https://neovim.io/doc/user/options/#'diffopt') limit alignment work by hunk size. Borrow the bounded second pass. [Delta](https://github.com/dandavison/delta/blob/99e86c49d0f76c4e91a37e8c942d88a7c99def0b/src/edits.rs#L130-L235) reuses tokenized lines and returns alignment separately from annotations, but commits greedily to a passing candidate. [Difftastic's punctuation example](https://difftastic.wilfred.me.uk/tricky_cases.html#punctuation-atoms) explains why a shared name should outrank a comma. Forge can still highlight the comma once the partner is known.

## Evidence required before adoption

These examples number rows from one. Check exact pairs separately from the byte ranges they produce.

| Removed rows in order | Added rows in order | Expected result |
| --- | --- | --- |
| `ring_bell()`, `quota = reserve(4)` | `quota = reserve(8)`, `seal_crate()` | Only 2 → 1, highlight only `4` and `8` |
| `unlock_gate()`, `stamp_ticket("east")`, `close_gate()` | `stamp_ticket("west")` | Only 2 → 1, leave both gate calls plain |
| `emit("tick")` twice | `emit("tock")` | No pair, also check the reverse |
| `emit("tick")` twice | `emit("tock")` twice | Equal counts cannot resolve duplicate identity |
| `emit(x, 2, z)` twice, `emit(x, 1)` | `emit(x, 2)` | No pair, removing the tied 8/9 candidates would promote the 6/8 candidate |
| `emit("tick")` twice, `flush(1)` | `emit("tock")`, `flush(2)` | Only 3 → 2 |
| `emit(x, 1)`, `emit(x, 2, z)` | `emit(x, 2)` | Only 2 → 1, the later candidate scores 8/9 against 6/8 |
| `open(1)`, `close(1)` | `close(2)`, `open(2)` | Neither tied crossing match |
| `left.save(x)`, `}` | `right.save(x)`, `]` | No pair from argument or punctuation |
| `send(x)` | `send(x, y)` | One pair, only new-side spans |
| `price("茶", 4)` | `price("茶", 8)` | One pair, byte ranges select only the digits |

Extend [display tests](../nvim/rust/forge/crates/forge-diff/tests/display.rs) and [saved projection tests](../nvim/rust/forge/crates/forge-diff-view/tests/saved_projection.rs). Compare one-row pages against a full render, including the existing JSON title edit. Check context boundaries, CRLF, missing final newline, invalid input, each existing limit and all-or-nothing span fallback. For small grids, enumerate the eligible alignments independently and check that every accepted pair occurs in every optimum. Reversing the sides must transpose the pairs. Exercise a known Plan Review signature, and retain the [deferred file filter regression](../nvim/rust/forge/crates/forge-git-status/tests/status/file_filter.rs#L12) for the first change.

Review real Rust, Lua, JSON and prose replacements before tuning. Label expected partners, unrelated rows and genuinely ambiguous cases without seeing matcher output. Hold out whole files for evaluation. Report correct, wrong and missed pairs separately for equal, shifted, unequal and repetitive runs. Count a forced choice in an ambiguous case as wrong. Compare the same inputs with positional pairing and greedy matching. Require fewer wrong pairs and more recovered edits on the held-out set, and publish the regressions as examples.

Measure the development host on identical inputs before and after the change. Separate initial listing, first expanded page and continuation. Report median and p95 latency for small edits, repetitive 64-by-64 runs, long lines near the byte allowance, oversized runs and saved hunks with many small replacements. Include a split page and distinguish cold demand from retained rows. Check that revisiting a page does not repeat alignment. Keep timing out of correctness assertions.

During implementation, review changed Status, PR and commit [protocol recordings](../nvim/lua/forge/tests/fixtures/protocol/) and replay their Lua consumers. Update [diff architecture](../nvim/contributing/forge/architecture/diff-presentation.md) and [user-facing diff behavior](../nvim/docs/forge/commands.md#declaration-visibility-and-presentation) with the corresponding change. Pairing is derived from the current comparison. Rolling back the matcher requires no saved-state migration.

## Decisions still open

Tune the similarity floor and ambiguity margin on the development examples, then freeze them before evaluating the held-out files. Record the measured latency cost before accepting either. For the Full-view follow-up, review a substitution, a deletion within a line and a pair split across pages with filters, copying, comments, navigation and partial staging. Decide which edits can share one physical row only after those examples preserve both sides.
