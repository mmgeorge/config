# Text correction verification

A correction that fires on valid words, or arrives after the user has moved on, is worse than none, so this feature needs evidence for both accuracy and latency. This reference records what was measured on Windows on 2026-10-29, and how to repeat it. macOS behavior is unverified.

The test machine ran Windows 11 Pro build 26300 on an AMD Ryzen 9 9900X, with Neovim 0.12.6, Rust 1.94.0, and the Cargo development profile.

## Accuracy

The historical `en-US-bigram-3` model passed all 18 development occurrences. The separate 32-occurrence held-out set corrected 15 of 16 errors and preserved all 16 correct controls, while `You may loose the connection` stayed a missed correction. These small samples did not establish general grammatical accuracy. The [evaluation record](../../rust/forge/crates/forge-spelling/evaluation/README.md) preserves that harness and its outputs.

The current `en-US-bigram-4` model preserves recognized English and configured vocabulary words. Contextual substitutions such as `form` to `from`, `then` to `than`, and `loose` to `lose` are no longer automatic corrections.

## Latency

The [measurement file](../../rust/forge/crates/forge-spelling/evaluation/windows-latency.json) records 120 completed words at 20 words per second in a fresh editor. All 120 corrections applied and redrew, and cold initialization took 1,782 ms while typing stayed usable. These measurements came from a paced benchmark outside the current suite.

| Measurement | p95 (ms) | p99 (ms) |
| --- | ---: | ---: |
| Typed boundary to applied edit | 1.43 | 1.55 |
| Typed boundary through Neovim redraw | 2.05 | 2.15 |

Single-sentence contexts with 10, 100, 1,000, and 10,000 preceding words reached redraw in 1.49, 1.47, 3.91, and 26.46 ms. A 10,000-fragment paragraph reached 45.08 ms, and neither case truncated input. Large contexts can exceed the 16 ms p95 target for short prose, and they stay asynchronous. Measurements end at Neovim's redraw completion, not at the physical display.

## Fixtures

Run the text fixtures with `lua-test` inside Harness. Outside Harness, select them with the Lua runner, which gives each case a fresh Neovim.

```nu
nu .forge/checks/lua-tests.nu --suite text
```

| Fixture | Behavior checked |
| --- | --- |
| `text::eligibility` | Lua Tree-sitter comments, code exclusion, and native guards |
| `text::stale_reply`, `text::async_lifecycle` | Continued typing, reply order, and host replacement |
| `text::harper_scopes` | Harper diagnostics, fixes, coordinates, and a document past its 120 KB default cutoff |

Rust tests run with `cargo nextest run --cargo-profile dev --locked -p forge-spelling --lib -E 'test(=<exact-test-name>)'`. Harper changes need no native rebuild.

## Known limits

The model deliberately leaves contextual errors unchanged when the original word is recognized. Unknown spellings still use frequency-based suggestions, so their automatic corrections can be wrong. Disabling `text_correction.enabled` cancels pending work and restores owned mappings without changing existing text.

The Backspace fallback must follow the original mapping's `replace_keycodes` flag. Converting an expression mapping's result a second time produces `word<80>kb` corruption.
