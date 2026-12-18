# Adding language support

Installing a language server does not add a grammar, declaration projection, or plan validation, so a language is supported only for the capabilities implemented and tested for it. This guide takes a language through each capability and shows what proves it works. It assumes familiarity with Tree-sitter and the [Languages](architecture/languages.md) chapter.

Syntax highlighting, declaration planning, LSP navigation, commit-message excerpts, and test selection are separate. Do only the steps for the capabilities you are adding. Repository check callbacks need no parser, so use [Extending project checks](extending-project-checks.md) for test-runner integration.

All `crates/...` paths are relative to `nvim/rust/forge/`.

## Current support

Rust, TypeScript (`.ts`, `.mts`, `.cts`), TSX, and Lua provide declaration plans. JavaScript provides declarations for source inspection. Complete configuration documents enter planning through `ConfigurationFormat::for_path` and retain their original values and layout.

## Language setup

Start with one entry in `forge-syntax/src/syntax/assets.rs`. Any grammar can register highlights, injections, context, units, filters, extractions, declarations, imports, references and plan queries. Each query must match that grammar. Use `SyntaxLanguage::capabilities()` to inspect the registered set and `supports()` to verify compilation.

Keep grammar-specific patterns in the language's query directory. Use `language.toml` for declaration constants and the following optional choices.

| Setting | When to use it | Default |
| --- | --- | --- |
| `declaration_profile` | Select `rust`, `typescript` or `lua` when source or plan syntax needs the corresponding repairs. | Normalize lines without grammar-specific repairs |
| `module_resolution` | Select `cargo` for Cargo package resolution. | `source_module` |
| `rename_profile` | Select `rust` or `typescript` when binding and receiver rules match. | No lexical rename evidence |

TSX shares both TypeScript profiles. Keep new repair and binding rules in their respective syntax adapters. Update the manifest digest when changing a spec or query. Run the registry tests before exercising consumers.

## Prerequisites

- Use the Rust toolchain pinned by `nvim/rust/forge/rust-toolchain.toml`, a C compiler, Neovim, and Nushell.
- Choose a pinned grammar revision, and keep the upstream license and source provenance.
- Use a small fixture project with relative local dependencies.

## Steps

1. **Declare the capabilities.** List the extensions, Neovim filetypes, declaration forms, visibility rules, and which references stay unchecked.
2. **Register the parser.** Pin the upstream grammar crate in the workspace manifest and inherit it in `crates/forge-syntax/Cargo.toml`. Vendor only when a required patch or incompatible binding prevents using it directly, and record that in `crates/forge-syntax/grammar/manifest.json`. Add one entry to `registry!` in `crates/forge-syntax/src/syntax/assets.rs`. Put the canonical name, grammar, aliases, path-only extensions, optional spec and queries together. [Updating Tree-sitter](updating-tree-sitter.md) covers query provenance.
3. **Register declaration queries.** Add `language.toml` and `declarations.scm` under `crates/forge-syntax/query/forge/<language>/`. Capture the declaration and its name, signature boundary, ownership, and visibility. Add `plan.scm` when the language can project plans. Keep signatures, fields, imports, documentation, and scopes while omitting executable bodies. Record the resolved declaration list and check the query against the pinned grammar.
4. **Register callable, import, and reference captures.** Record parameters and return types in `declarations.scm` and add `imports.scm` and `references.scm` for indexing. Capture the referenced member token and keep its original expression and inferred name separate. Use one-based lines and zero-based UTF-8 byte columns. Record the resulting index and test repeated occurrences, ambiguous receivers, and non-ASCII text.
5. **Integrate saved-plan behavior.** Review `crates/forge-plan/src/declaration/` for call and conformance rules, `forge-plan/src/references.rs` for proposal references, and `forge-plan-review/src/workspace_definition.rs` for navigation. Decide which internal references can be validated and which stay unverified. Do not use the current workspace as proof that a changed proposal is valid.
6. **Verify optional navigation.** Check the inspection filetype against an enabled Neovim client's filetypes and workspace root. Keep server commands and settings in Neovim. Agent workspace selection uses the project keys in `forge.lsp.project` and the host tool schema. Adding a grammar requires no server or workspace key.
7. **Add tests.** Cover a local declaration, a relative dependency, and a member-reference case in the Rust declaration tests, and add a case to `nvim/lua/forge/tests/integration/views/plan_review/plan_review.test.lua` when editor navigation changes.
8. **Verify commit excerpts.** Exercise `ParsedSource::outline` against real source in `crates/forge-syntax`. Verify the resulting context in `src/runtime/commit_message/excerpt.rs`. See [Commit-message excerpts](#commit-message-excerpts).
9. **Verify the complete path.** Run the targeted Rust and editor tests. With a running project language server, confirm manually that the editor selects the definition token and can return to the plan. Update the relevant architecture chapter.

## Structural diff support

The [unit checklist](diff-units.md) maps the first 34 language suites to focused cases.
JSX uses the JavaScript parser. The Rust runner names `common_lisp`, `csharp`,
`markdown` and `nushell` correspond to the grammar names `common_lisp`, `c_sharp`,
`markdown` and `nu`. A units query establishes structural input. Highlighting,
binding analysis, plan projection and LSP workspace support require separate evidence.

A language can start with a parser and a normalized query. The JSON entry demonstrates this path without declarations, planning or a language server.

1. Add `query/forge/<language>/units.scm` inside `forge-syntax`. Include `units` in the entry's `forge` queries and record the query's SHA-256 in `query/manifest.json`. Inherit compatible patterns where possible.
2. Capture each owner and its roles together. JSON uses `(pair key: (string) @unit.key value: (_) @unit.value) @unit.field` so a nested key stays with its own field. Give containers their own captures. Verify subjects, nesting, UTF-8 byte ranges and ambiguous siblings in `forge-syntax/tests/normalized.rs`.
3. Add a [source pair](verification-by-area.md#source-comparison-fixtures) and register the language in `forge-diff/tests/languages/main.rs`. Add a focused assertion for the intended behavior and a control that would catch an incorrect match.
4. Opt into declarations, extraction, filters and context independently. For lexical rename tracking, set `rename_profile` in a registered `language.toml` only when the scope and receiver rules agree. TSX shares the TypeScript profile. A new binding model belongs in a module under `syntax/rename/grammar/` with its own rules and a profile entry in `grammar.rs`. Exercise shadowed names and ambiguous receivers before enabling it.

## Planning and navigation

The agent LSP tools use the declaration query to get identifier coordinates, ranges, nesting, and visibility. Leave unknown visibility explicit and run the Agent LSP tools checks listed in [Verification by area](verification-by-area.md#summary).

When projection emits a declaration form the bundled source grammar rejects, adapt the plan parse in `crates/forge-syntax/src/syntax/plan_surrogate.rs`. Do not rewrite repository source or save parser placeholders in the plan. If validation instead changes tokens on re-projection, check that extraction visits retained syntax before discarding bodies or initializers. For example, a TypeScript field's retained decorator arguments can contain methods even when extraction discards the field initializer. Add a regression that extracts the source, formats and reparses the plan, and compares declaration contracts. If the repair changes text lengths, verify that navigation still uses the original plan's token positions.

## Acceptance checks

| Boundary | Required evidence |
| --- | --- |
| Parsing and projection | Valid source extracts, formats, saves, reopens, and keeps source coordinates. |
| Commit excerpts | Complete signatures and the first 20 changed body lines survive, and omissions keep exact change counts. |
| Plan-only behavior | New declarations navigate internally without an LSP, and invalid internal references stay rejected. |
| Existing source | A real project server resolves local and relative-dependency definitions. |
| Unavailable analysis | Missing clients, empty results, and timeouts do not block plan saving. |
| Stale results | A changed source, plan revision, view, or client cannot apply an old definition result. |
| Editor behavior | Navigation selects the expected token or source buffer, without a popup, and return navigation works. |

## Commit-message excerpts

Commit generation uses `SyntaxLanguage::for_path` and the shared syntax engine, independently of planning and LSP navigation. Registering a grammar does not establish signature-aware excerpts, so verify these behaviors:

- Declaration extents, multiline signatures, closing delimiters, nested declarations, and imports are recognized.
- Inline callbacks stay in source order, and bound functions keep their binding.
- Same-named methods and overloads keep separate budgets.
- A byte cutoff keeps both old and new signatures, or neither.
- Added and removed callables keep only their signatures, including inline bodies.
- Plain diff fallback works when no grammar is available or a declaration cannot be parsed.

For signature-aware excerpts, check source order, callback ownership and import filtering in the [outline implementation](../../rust/forge/crates/forge-syntax/src/syntax/outline.rs) and [commit excerpt selection](../../rust/forge/src/runtime/commit_message/excerpt.rs). Check diff excerpts for languages without signature support. When changing syntax highlighting, inspect the rendered colors in Neovim.

## Troubleshooting

| Symptom | Check |
| --- | --- |
| Highlighting works, but plan capture skips the file | Check the resolved plan projection query or the configuration format's admission rules. |
| Excerpts omit signatures or include body text | Check `ParsedSource::outline` and the grammar's body and name fields. |
| A query no longer matches | Compare the grammar's `node-types.json`, field names, and predicates. |
| A jump selects a receiver instead of a member | Check extraction byte columns and LSP encoding conversion. |
| No running client matches | Check the configured filetype, project root, and definition capability. |
| Only proposed references fail | Check saved-plan resolution. Do not add generated source. |
| A fixture downloads many dependencies | Replace them with tiny relative local packages. |
