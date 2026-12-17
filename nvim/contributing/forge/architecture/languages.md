# Languages and syntax

Status uses `ParsedSource::diff_units` to inspect complete statements in
an admitted raw replacement. It reads byte ranges from the existing root
and leaves injected syntax and highlighting unchanged. The diff engine owns
matching, fallback and the projection onto physical source rows.

A language feature can work in one consumer and silently fail in another, because Forge's language support is several independent capabilities rather than one switch. Tree-sitter supplies syntax analysis, declaration projection, token coordinates, and highlighting. No language server parses or validates a virtual plan.

[Adding a language](../adding-language.md) and [Updating Tree-sitter](../updating-tree-sitter.md) are the procedures, and [Agent LSP tools](lsp.md) covers semantic queries.

## Capabilities

| Capability | Source of truth | Result |
| --- | --- | --- |
| Native syntax rendering | `forge-syntax/src/syntax/assets.rs` and grammar dependencies | Highlight and injection captures |
| Enclosing diff context | `query/forge/<language>/diff_context.scm` | Named scopes around changed lines, including TypeScript and TSX type aliases |
| Diff filter classification | `query/forge/<language>/diff_filters.scm` | `@filter.import` for import statements and `@filter.type` for type declarations |
| Diff presentation evidence | `diff_filters.scm` | `@diff.policy` declares indentation and signature-suffix behavior. `@diff.movable_method` identifies methods eligible for unchanged-move matching. |
| Extracted helpers | `query/forge/<language>/diff_extractions.scm` | Lexical containers, callable boundaries, bindings, and call targets. A language without this query shows ordinary edits. |
| Source declarations | `query/forge/<language>/declarations.scm` | Named declarations, signature and body ranges, nesting, and visibility |
| Declaration planning | `query/forge/<language>/design.scm` | Body-free interfaces, imports, fields, and documentation |
| Complete configuration planning | `ConfigurationFormat::for_path` | Validated configuration with its original text |
| Structural references | `query/forge/<language>/references.scm` and `imports.scm` | Scopes, bindings, namespaces, imports, and source coordinates |
| Call changes | `forge-call-analysis` | Rust and Lua adapters compare definitions and direct calls across captured revisions |
| Commit-message excerpts | `ParsedSource::outline` and `src/runtime/commit_message/excerpt.rs` | Signatures and changed-body excerpts, with plain diff fallback |
| Workspace definitions and agent queries | The shared Lua LSP adapter and the running project server | Definitions, references, and diagnostics for real source |
| Check invocation | Harness typed inputs and literal argv substitution | One configured command with recorded inputs |

Rust, TypeScript, TSX, JavaScript, and Lua provide source declarations. Rust, TypeScript, TSX, and Lua also provide plan projection. Python, CUE, C, and C++ have syntax and commit excerpts. The `.scm` extension selects the Tree-sitter query grammar.

Each language's `declarations.scm` marks Semantic diff heading candidates with
`#set! diff.outline`. Unmarked members still participate in declaration analysis
but their diff rows belong to the enclosing heading. TSX inherits TypeScript's
rules, and both use the shared ECMAScript rules. The heading takes its default
fold state from the displayed declaration, regardless of the change direction.

Parse errors disable only the affected declarations, so a recovered C or C++ header still produces excerpts.

Rust plan capture recognizes visible opaque types in `extern` blocks, including Wasm bindings. The bundled grammar treats these declarations as errors. The declaration parser reparses that specific syntax as a type alias and maps its ranges back to the original source. Neither the saved proposal nor its navigation positions include the temporary alias value.

## Parsers and queries

`forge-syntax/Cargo.toml` inherits upstream grammar dependencies pinned by the workspace manifest, and `SyntaxLanguage::grammar` consumes each crate's language entry point. Prefer this path for a new language. WGSL, CUE, and LaTeX keep local parser sources, recorded in `forge-syntax/grammar/manifest.json` and compiled by `forge-syntax/build.rs`, because their upstream bindings need older Tree-sitter runtimes. The patched PowerShell grammar is a Cargo path patch under `forge/vendor/`.

Harness uses Bash, Zsh, and Nushell grammars for [shell approval analysis](permissions.md#shell-command-analysis), and its classifier must keep rejecting unresolved execution after parser updates. The repository-owned `algorithm` grammar parses plan Algorithm blocks.

`forge-syntax/query/manifest.json` records query provenance, and `QUERY_ASSET` embeds the query text. Neovim reads its own runtime overrides in `nvim/queries/`. Query node names, fields, predicates, and capture order must match the selected grammar.

Each Forge language directory under `forge-syntax/query/forge/` supplies its own capabilities. `language.toml` gives the inspection filetype, qualified name separators, and trivia and delimiter spellings. The declaration query identifies each `@declaration` and `@declaration.name`, with optional body, value, prefix, and owner captures. An `@annotate` pattern can contribute facts to an existing record. Later patterns override earlier properties on the same node, and the widest owner sets the extent. Properties identify the role, member visibility, and initial fold state. The extractor establishes nesting from source ranges and resolves visibility after the parent is known.

Plan consumers read the same declaration evidence for visibility, signatures, and ownership. Imports carry statement and leaf positions, and Rust group prefixes compose from the enclosing captures. The reference index adds scope and namespace evidence for plan validation without adding its local bindings to Status or the agent declaration list. Harness resolves those references against its Cargo and source-module graphs.

The registry compiles structural queries on first use and caches each capability independently. A failed query disables that capability and logs the error once. Highlights and injected hunk context keep their own query passes. The complete query tests check compilation and verify that every bundled query is reachable through a production consumer, including inherited and overridden assets.

## Declarations and coordinates

The runtime shares one `SourceAnalysis` across diff, LSP and planning. A `ParseRequest` selects a grammar and immutable source version. The cache key includes the grammar, byte digest and representation. Raw, Git-canonical and display-only inputs remain distinct. The shared pool admits parse, declaration and highlighting jobs separately. A synchronous worker can claim a newly discovered input inline without waiting for a job queued behind itself.

A `ParsedSource` owns the root and line offsets. Its declaration and import queries retain ordered capture evidence for that tree. Source extraction omits plan-only patterns when interpreting the evidence. Parsers, borrowed nodes and cursors stay local to each traversal. A rendering request prepares a `HighlightedSource` with captures, an interval index and included-range injection trees. Structural work remains available after a highlight failure.

Each `CallAnalyzer` receives the two captured file namespaces, changed paths and rename pairs. It discovers named functions and methods, supplies lexical identities and fingerprints, and resolves callers on each side. The shared `Declarations` helper pairs unique identities across file renames, assigns comparison-local IDs and combines repeated sites by caller and target. Adapters return definitions with their change kind and source positions plus one edge per relationship. Each edge retains its earliest byte offset on each side. The editor's live language servers do not participate.

- `forge-call-rust` uses rust-analyzer's syntax and IDE libraries. One analysis host assigns stable file IDs across both revisions. Each Cargo package owns a source root shared by its targets. Nested packages own their subtrees, and files outside packages share a fallback root. The crate graph links local path dependencies across roots. The adapter loads the host toolchain's `rust-src` for Cargo projects and applies the next revision in memory. It never builds the reviewed project or runs its build scripts or procedural macros.
- `forge-call-lua` uses the syntax worker's cached declaration and binding evidence and the captured set of module paths. For unshadowed `pcall` and `xpcall`, it resolves the first argument as the protected call target.
- `forge-call-typescript` is reserved for a future implementation. It accepts no paths, so JavaScript, TypeScript and TSX files do not start a worker.

Rust discovers declarations with rust-analyzer syntax before loading either semantic workspace. A side with no edits needs no reference search. For each edited function, the adapter restricts rust-analyzer's usage search to changed files, follows explicit import aliases and keeps direct function and method calls. It queues enclosing functions once per revision and preserves edges from shared callers. Function values passed as arguments do not count as invocations.

Rust skips implicit `Drop::drop` destructors. Method labels use the implementing type or the declaring trait. For named types the label omits module paths and generic arguments, while the pairing identity retains them. Free functions keep their bare names.

Concrete calls link to the resolved method. For calls through a trait object or generic bound, the adapter searches the resolved trait declaration once per revision and groups possible implementations under it. When the declaration lives outside the changed files, the caller links directly to those candidates. The graph cannot determine which implementation runs at runtime.

Generic type paths and explicit imports in changed Rust files select potential wrapper dependencies. For each revision, the adapter matches direct dependencies against the owning package's entry in the nearest captured `Cargo.lock`. It reads matching crates.io sources from Cargo's local cache and enables the requested features, including those inherited from the workspace. Library roots supply type information for calls through wrappers such as Tokio mutex guards. Only local definitions in changed files enter the displayed graph. Missing or ambiguous locked sources, transitive registry dependencies, Git dependencies and generated code can leave calls unresolved.

The requesting future owns the analysis lifetime. Rust registers the database's local cancellation token with that request. Dropping the future signals the token so a superseded comparison can stop inside a semantic query. The worker catches Salsa cancellation at the comparison boundary and discards the database.

To add an adapter, implement `forge_call_analysis::CallAnalyzer` in a language crate, register it in the Status graph, and include any required configuration paths in Git capture. Test definition pairing, UTF-8 navigation and calls that resolve to different definitions on the two sides.

Plan projection admits signature-only captures for plan review. Complete configuration documents use their own validation and inspection filetype even when a highlighting grammar is unavailable. Formatting can move rows, so source-token maps stay separate from displayed coordinates.

Forge's declaration files use a language-specific plan format, not a separate grammar or compilable source. `forge-syntax/src/syntax/plan_surrogate.rs` adapts that format to the bundled source grammars. For example, the TypeScript adapter supplies temporary method bodies for decorated signatures and methods inside decorator arguments, then maps the tree back to the original plan byte ranges. Capture still parses real TypeScript as source, and the temporary bodies never enter saved or displayed declaration text.

`PlanSurrogate` also supplies the coordinate-preserving Rust public macro substitution and synthesizes Lua function signatures and qualified table members from captured source nodes.

Lua functions assigned to bracket-indexed keys keep their assignment syntax in
the plan. For example, `T["Interrupt"] = function(key) end` preserves the key
and parameters without the implementation. Lua does not allow bracketed keys
after the `function` keyword in a named declaration.

The Rust navigation boundary uses one-based lines and zero-based UTF-8 byte columns. The Lua adapter converts columns to each client's position encoding, and source digests guard both directions. An LSP result describes current project source, and cannot prove that a changed virtual signature type-checks.

## Syntax analysis

Native rendering and structural queries analyze complete sources without byte, line, capture, or decoration limits. The shared worker pool bounds concurrent jobs and propagates cancellation and deadlines. The syntax cache keeps up to 4,096 roots. Each root builds its declaration and import outline on first use. Commit prompt previews, commit generation, and transcript excerpts share that outline for the same source and grammar. Eviction releases cache ownership while live views retain their results. Closing source admission wakes waiters and leaves pool shutdown to the runtime. See [Git repositories](git-repositories.md#statistics-and-caches) for the shared analysis cache budgets.
