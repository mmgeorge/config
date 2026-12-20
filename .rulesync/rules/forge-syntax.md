---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/plugins/forge/rust/crates/forge-syntax/**/*'
  - 'nvim/plugins/forge/rust/vendor/tree-sitter-powershell/**/*'
  - 'nvim/plugins/forge/rust/vendor/grammar-manifest.json'
  - 'nvim/plugins/forge/rust/Cargo.toml'
  - 'nvim/queries/**/*'
  - 'nvim/tools/check_forge_assets.nu'
---
# Forge language support

Read `nvim/plugins/forge/contributing/architecture/languages.md`. Identify the requested capabilities, filetypes, aliases and path extensions. Use the pinned toolchain, a C compiler and small local dependency fixtures. Paths below start at `nvim/plugins/forge/rust/crates/forge-syntax/` unless stated otherwise.

## Register or update a grammar

1. Pin the upstream grammar in the workspace manifest, inherit it in the crate and refresh the lockfile. Keep local sources only for required patches or incompatible bindings. Preserve upstream provenance and license. Refresh only affected entries in `grammar/manifest.json`. Check parser and scanner compilation in `build.rs`. Never edit generated parser tables. For Algorithm use its grammar README and pinned CLI and ABI. For PowerShell follow the vendor patch notes and update `vendor/grammar-manifest.json` in the Rust workspace.
2. Add a single registry entry in `src/syntax/assets.rs` for the parser, names, path-only extensions, optional language spec and query packs. Check runtime compatibility across all grammars after runtime changes. Neovim's parser installation is independent.
3. Compare the grammar's node types, fields and predicates with each native query, inherited query and Neovim override in `nvim/queries/`. Check capture order, highlights and injections. Record provenance and changed SHA-256 hashes in `query/manifest.json`. Keep versions in manifests and lockfiles. Outside Harness the asset verifier is `nu nvim/tools/check_forge_assets.nu` from the repository root.
4. Check registry reachability and compilation separately. `capabilities()` lists registered assets and `supports()` checks the compiled query. Run affected syntax and consumer checks. For Bash, Zsh, Nushell or PowerShell also verify `permissions::` rejection of unresolved commands.

## Implement only the requested capabilities

Use `query/forge/<language>/` for language-specific patterns. Add or inherit compatible queries independently.

- **Diff.** Start with `units.scm` and register `units`. Capture owners, subjects and child roles together so nested keys and call targets stay local. Verify UTF-8 ranges, repeated siblings, nesting, malformed input, incremental equivalence and fallback in `tests/normalized.rs`. Compare equivalent constructs across languages. Add context, filters and extractions independently. For requested fixtures use the `forge-diff-units` skill.
- **Bindings.** Enable a compatible Rust or TypeScript `rename_profile` in `language.toml` only after checking shadowing, repeated names and ambiguous receivers. New adapters belong under `src/syntax/rename/grammar/`. Keep grammar names out of shared matching and rendering.
- **Declarations.** Capture names, parameters, return types, signature boundaries, owners and visibility in `declarations.scm`. Keep unknown visibility explicit. Add import and reference captures for indexing. Preserve the member token separately from its expression and inferred name. Verify recorded declarations, non-ASCII tokens and one-based lines with zero-based UTF-8 byte columns.
- **Plans.** Use `plan.scm` for body-free interfaces that retain fields, scopes, documentation and imports. Choose `declaration_profile` only for compatible syntax repairs and `module_resolution` for Cargo or source modules. Keep parser substitutions in `src/syntax/plan_surrogate.rs`. Verify extraction, formatting, reparsing, saved revisions, internal references, invalid references and original positions. Never use live source as proof of a proposed change.
- **Navigation.** Neovim owns optional LSP configuration. Check local and relative-dependency targets, stale replies, unavailable clients, timeouts and return navigation. A grammar alone needs no new LSP workspace key. Cover changed editor behavior in the plan review tests.
- **Commit excerpts.** Check the syntax outline and host excerpt selection for multiline signatures, imports, nested callbacks, overload budgets and changed body lines. Verify omission counts, paired signature cutoffs and plain diff fallback.

Keep the language overview current when capabilities change. Report unsupported features and missing checks separately.
