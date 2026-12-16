# Pair similar lines before highlighting changed text

Forge currently pairs removed and added lines by position when a replacement has equal line counts, and skips inline highlights when the counts differ. Equal counts are not evidence that two statements correspond.

## Plan

Replace positional pairing in [`forge-diff/src/intraline.rs`](../nvim/rust/forge/crates/forge-diff/src/intraline.rs) with bounded, order-preserving alignment that can leave either side unmatched. Tokenize each line once per replacement run. Score shared identifiers and literals above punctuation or indentation. Use binding or call roles if already available from Tree-sitter, but never parse a file solely for highlighting. Run the character diff only on confident pairs. Unmatched lines keep their plain addition or deletion background.

Use the same matcher for source-backed and saved patch views. Keep it off the initial file-list path, skip pure additions and deletions, and respect existing work limits. Compare expanded-page latency against positional pairing on both small edits and repetitive runs. Prior art: [Neovim’s line alignment](https://github.com/neovim/neovim/blob/master/src/nvim/linematch.c) and [Difftastic’s treatment of punctuation](https://difftastic.wilfred.me.uk/tricky_cases.html#punctuation-atoms).

## Synthetic test cases

- **Equal counts, wrong ordinal:** Replace `ring_bell()` and `quota = reserve(4)` with `quota = reserve(8)` and `seal_crate()`, in that order. Pair old row 2 with new row 1. Highlight only `4` and `8`. Leave the two calls unpaired.
- **Unequal counts, clear counterpart:** Replace `unlock_gate()`, `stamp_ticket("east")`, and `close_gate()` with just `stamp_ticket("west")`. Pair the ticket calls despite the 3-to-1 run.
- **Duplicate candidates:** Replace two identical `emit("tick")` lines with one `emit("tock")` in a single run. Without evidence favoring either old line, keep line colors only.

Expose accepted pairs separately from highlight spans. They can support better modified-line detection later, but do not change yellow `~` rows, filters, raw hunk IDs, or staging behavior in this first change.
