---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/plugins/forge/rust/crates/forge-diff/**/*'
  - 'nvim/plugins/forge/rust/crates/forge-diff-view/**/*'
  - 'nvim/plugins/forge/rust/crates/forge-syntax/**/*'
  - 'nvim/plugins/forge/rust/crates/forge-source-view/**/*'
  - 'nvim/plugins/forge/rust/crates/forge-git-status/**/*'
  - 'nvim/plugins/forge/rust/crates/forge-plan-review/src/review_diff.rs'
  - 'nvim/plugins/forge/lua/forge/render/hunk*.lua'
  - 'nvim/plugins/forge/rust/crates/forge-plan-review/src/review_alignment.rs'
  - 'nvim/plugins/forge/rust/crates/forge-github-review/**/*'
  - 'nvim/plugins/forge/lua/forge/*diff*.lua'
  - 'nvim/plugins/forge/lua/forge/render/*diff*.lua'
  - 'nvim/plugins/forge/lua/forge/inline_removals.lua'
  - 'nvim/plugins/forge/lua/forge/views/status/**/*'
---
# Forge diff engine

Read `nvim/plugins/forge/contributing/architecture/diff-presentation.md` and `languages.md` before changing comparison behavior. Use the same engine for buffers, Git, captured edits, plans and review. Keep repository access, generation checks and write authorization in the caller. Pass loaded sources or a lazy document resolver into the engine. Listing changed paths must not parse their contents. Keep cross-document matching off by default and restrict it to explicitly selected unresolved candidates.

- **Normalize syntax before deciding diff behavior.** Map grammar nodes to shared source facts in the language's Tree-sitter queries. Extend that vocabulary when a fact is missing. Do not teach filters, presenters, or editor renderers a language name, node spelling, or example-specific token pattern. Preserve the raw edit when syntax evidence is unavailable or ambiguous.
- **Select edits once, then present them.** File membership, Full rows, and Semantic headings must agree on which original edits survive all active filters. Choose context once for those edits in the requested presentation. Context and spacing must never admit a hidden edit or keep an empty declaration alive. Apply syntax highlights to final display coordinates and resolve navigation and writes against original source coordinates.
- **Diff hunks:** Actions that write state or call Git, such as staging, comments, and viewed state, use raw zero-context hunks. Merged display hunks are presentation only, so expand `raw_hunks` before any such action.

## Passes and ownership

- Keep orchestration in `forge-diff/src/comparison/pipeline.rs`. Compute exact edits first. Map byte ranges on both sides to affected syntax and expand to the smallest sufficient scope, including competing bindings and affected references. Skip stable subtrees recursively. Use unchanged siblings as anchors and retain unmatched additions and deletions for moves, renames and extraction.
- Keep structural, line and token matching separate under `matching/`. Match owners before children, resolve unclaimed line gaps, then refine accepted pairs into token spans. Preserve exact source coordinates when resolving displaced relationships. Reject ambiguous matches and retain both sources on fallback.
- Add a pass when a distinct stage consumes or produces shared analysis. Put independent heuristics in focused modules inside their owning stage. Share indexes and traversals when rules consume the same candidates. Keep scoring, conflict resolution and decision publication distinct. Avoid case-specific branches and consumer-specific matchers.
- Store comparison decisions once. Let `forge-diff-view` group, page, filter and split them without parsing or rescoring. Preserve both sides’ raw zero-context edit identities through reflow and moves. Resolve actions back to every contributing raw edit and validate the captured generation before writes.
- Keep the public API small. Migrate callers and remove obsolete entry points. Borrow text and use half-open UTF-8 byte ranges. Share source versions, parsed roots, normalized units and immutable results. Reuse compatible trees on updates. Respect cancellation, work admission and cache accounting. Profile parsing, cache hits and misses, individual passes and fallback work through the existing profiling sink. Measure cold, warm, incremental and paged paths when changing costs.
