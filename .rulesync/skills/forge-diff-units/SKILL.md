---
name: forge-diff-units
description: >-
  Write and independently review Forge single-file diff unit test pairs,
  predictions, and assertions under forge-diff and forge-diff-view. Use when
  authoring new diff unit fixtures or running the two-pass blind review
  workflow on diff unit cases.
targets:
  - '*'
---

# Forge Diff Unit Cases

Coordinate single-file diff unit authoring and independent two-pass review without leaking expectations across roles.

## Workflow

1. **Assign disjoint roles.** For new cases, assign one writer per language using [references/write.md](references/write.md) and the relevant rows in `nvim/plugins/forge/contributing/diff-units.md`. Keep shared registration, saved checks, and any shared TUI session on the parent.
2. **Review existing cases blind first.** Give an independent reviewer only [references/review.md](references/review.md) and the `case.before.<ext>` / `case.after.<ext>` source pairs in a fresh context. Keep the checklist, author reports, and expected output hidden until all Pass 1 predictions are recorded.
3. **Challenge and reconcile.** Release Pass 2 against the live display, tests, and `diff-units.md`. Preserve disagreements and resolve them against source, reconciling one record per assigned pair.

## References

- [references/write.md](references/write.md): Procedure for designing pairs, recording pre-run predictions, and encoding Rust assertions.
- [references/review.md](references/review.md): Two-pass read-only review procedure (Pass 1 blind prediction, Pass 2 live TUI and assertion challenge).
