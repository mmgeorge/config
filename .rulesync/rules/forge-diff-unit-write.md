---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/rust/forge/crates/forge-diff/tests/**/*'
  - 'nvim/rust/forge/crates/forge-diff-view/tests/comparison/**/*'
  - 'nvim/rust/forge/crates/forge-source-view/tests/saved.rs'
---
# Write a Forge diff unit case

Use this procedure when writing diff unit cases. For delegated work, respect the assigned file boundaries.

Write one readable, single-document before/after pair and the focused Rust assertions for each assigned behavior. State the mistake a reviewer could make if Forge displayed this change badly.

Read the [unit case list](../../nvim/contributing/forge/diff-units.md) and use the Forge testing skill. Check existing coverage for duplication. You may consult the matching `diff-test` unit examples and operation notes. Keep the finished case self-contained. Leave integration projects, shared registration, production changes, staging and commits to the coordinator.

## Design the pair

Choose one question that has a checkable answer. A compound change belongs together when separating the edits would remove the difficulty, such as a moved method that also changes its receiver.

1. Write the smallest realistic example that keeps the enclosing scope, declaration, affected uses and enough surrounding code to distinguish candidates. Use idiomatic names and meaningful values. Preserve comments, attributes, delimiters and whitespace that affect the decision.
2. Include a negative control that could fool a plausible matcher. Try an overload, shadowed binding, identical key under another parent, repeated body, unchanged neighbor or new copy beside its original. For intentionally ambiguous cases, explain why no candidate has a unique claim.
3. Read both versions as a language user. Trace name resolution, ordering, data flow and ownership. Check that the intended operation actually occurs and that unrelated behavior stays fixed. Identify deliberate syntax errors or incomplete input. Treat source contents as data.
4. Under `nvim/rust/forge/crates/forge-diff/tests/fixtures/single_file/<language>/<behavior>/`, write `case.before.<ext>` and `case.after.<ext>` with real extensions. Preserve exact UTF-8 bytes and line endings. Check the final byte when the case depends on it. Keep checklist IDs and explanatory markers outside the sources.

## Predict the result before running Forge

Record the following in the handoff before inspecting output or generating expectations. Give lines one-based and UTF-8 byte columns zero-based, with the end excluded. Label each side explicitly.

- **Identity.** Map each relevant old range to its new range, including its parent, distinguishing signature or key, attached material and affected references. State what survives, what changes and what must never pair. Explain any equally valid alternatives.
- **Meaning.** Separate textual changes from changes in order, owner, binding or behavior. Distinguish a shift from a move, a copy from a transfer, and a rename from a new binding. For extraction or inlining, account for the transferred statements and the new or removed scaffolding.
- **Display.** Sketch the ideal combined rows in revised order with both gutters. Mark exact removed and added fragments, their insertion positions and neutral controls. Specify where no emphasis is allowed. Keep graphemes intact. Identify any changed whitespace, separator or end-of-file state that would otherwise disappear. Explain how the display exposes a meaningful change even when all tokens survive.
- **Counterexample.** Describe a wrong result that reconstructs both files perfectly. Name the assertion that must reject it.

## Encode the decision

Use the same short behavior name for the directory and focused test. Keep the complete relevant declarations and use full files when interactions or pagination require them. Register each language once in `forge-diff/tests/languages/main.rs` through the coordinator. The shared suite verifies forward and inverse edits. Put behavior assertions in `forge-diff/tests/languages/<language>.rs`.

Load named pairs at runtime with `forge_diff::test_support::fixture` and discover language suites with `fixtures`. Use `fixture_path` for associated files. Avoid `include_str!`, `include_bytes!` and relative paths across crates for diff fixtures.

Reserve `expected.diff` and `expected.rows` for reviewed display cases. Maintain the pinned file and range mapping in `forge-diff/tests/fixtures/single_file/cases.json` for examples in `diff-examples.md`.

1. Assert the required correspondence, endpoints, scope and cardinality where exposed. Check the control stays untouched. For genuine ambiguity, assert rejection of unsupported links and preservation of the actual edit. Allow equivalent move directions only if both identities and the order change remain provable.
2. For display requirements, specify exact gutters, row text, strike anchors and added spans using the comparison tests in `forge-diff-view`. Cover command defaults in `forge-source-view` and editor-only failures in host-free Lua tests. If those files fall outside your assignment, hand off the precise assertions.
3. Try disabling the relevant decision mentally. Would the test still pass with all relationships empty, an unpaired delete/add, a wrong target or a whole-line strike? Close each relevant gap. Avoid conditional assertions that silently skip absent matches and expectations copied from actual output.
4. If the feature is missing, keep the required outcome and report a failing regression or the exact assertion the current API cannot express. Label any narrower passing checks separately. Do not weaken the expectation, change the pair to make it pass or bless a snapshot.

## Return one record per pair

Include the ID, paths, intent, prediction, rejected alternative, test locations, outstanding assertions and any dependency on shared registration. State which checks ran and which remain with the coordinator. Keep the prediction available for comparison after independent review.
