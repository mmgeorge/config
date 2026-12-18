# Languages and syntax

Forge shares an immutable parse across structural comparisons, declaration
inspection and highlighting. The syntax service describes each source
independently. The diff engine decides which units correspond, then
the presentation layer projects those matches onto source rows.

One registry associates each linked grammar with its names, extensions, optional language spec and query packs. Each consumer checks the capability it needs. Tree-sitter supplies syntax analysis, declaration projection, token coordinates, and highlighting. No language server parses or validates a virtual plan.

[Adding a language](../adding-language.md) and [Updating Tree-sitter](../updating-tree-sitter.md) are the procedures, and [Agent LSP tools](lsp.md) covers semantic queries.

## Capabilities

| Capability | Source of truth | Result |
| --- | --- | --- |
| Native syntax rendering | `forge-syntax/src/syntax/assets.rs` and grammar dependencies | Highlight and injection captures |
| Enclosing diff context | `query/forge/<language>/context.scm` | Named scopes around changed lines, including TypeScript and TSX type aliases |
| Normalized diff units | `query/forge/<language>/units.scm` | Syntax categories, parent roles, subjects and original UTF-8 byte ranges |
| Diff filter classification | `query/forge/<language>/filters.scm` | `@filter.import` for import statements and `@filter.type` for type declarations |
| Diff presentation evidence | `filters.scm` | `@diff.policy` declares indentation and signature-suffix behavior. `@diff.movable_method` identifies methods eligible for unchanged-move matching. |
| Extracted helpers | `query/forge/<language>/extractions.scm` | Lexical containers, callable boundaries, bindings, and call targets. A language without this query shows ordinary edits. |
| Source declarations | `query/forge/<language>/declarations.scm` | Named declarations, signature and body ranges, nesting, and visibility |
| Declaration planning | `query/forge/<language>/plan.scm` | Body-free interfaces, imports, fields, and documentation |
| Complete configuration planning | `ConfigurationFormat::for_path` | Validated configuration with its original text |
| Structural references | `query/forge/<language>/references.scm` and `imports.scm` | Scopes, bindings, namespaces, imports, and source coordinates |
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

The ten query kinds share one lazy cache keyed by language and capability. `SyntaxLanguage::capabilities()` lists registered queries without compiling them. Presentation passes request highlights, context and injections separately and propagate compilation errors. Structural callers fall back when a query is unavailable. The cache reports each compilation failure once. The complete query tests check compilation and verify that every bundled query is reachable through a production consumer, including inherited and overridden assets.

## Declarations and coordinates

The runtime shares one `SourceAnalysis` across diff, LSP and planning. A `ParseRequest` selects a grammar and immutable source version. The cache key includes the grammar, byte digest and representation. Raw, Git-canonical and display-only inputs remain distinct. The shared pool admits parse, declaration and highlighting jobs separately. A synchronous worker can claim a newly discovered input inline without waiting for a job queued behind itself.

A `ParsedSource` owns the root and line offsets. Its declaration and import queries retain ordered capture evidence for that tree. Source extraction omits plan-only patterns when interpreting the evidence. Parsers, borrowed nodes and cursors stay local to each traversal. A rendering request prepares a `HighlightedSource` with captures, an interval index and included-range injection trees. Structural work remains available after a highlight failure.

Plan projection admits signature-only captures for plan review. Complete configuration documents use their own validation and inspection filetype even when a highlighting grammar is unavailable. Formatting can move rows, so source-token maps stay separate from displayed coordinates.

Forge's declaration files use a language-specific plan format, not a separate grammar or compilable source. `forge-syntax/src/syntax/plan_surrogate.rs` adapts that format to the bundled source grammars. For example, the TypeScript adapter supplies temporary method bodies for decorated signatures and methods inside decorator arguments, then maps the tree back to the original plan byte ranges. Capture still parses real TypeScript as source, and the temporary bodies never enter saved or displayed declaration text.

`PlanSurrogate` also supplies the coordinate-preserving Rust public macro substitution and synthesizes Lua function signatures and qualified table members from captured source nodes.

Lua functions assigned to bracket-indexed keys keep their assignment syntax in
the plan. For example, `T["Interrupt"] = function(key) end` preserves the key
and parameters without the implementation. Lua does not allow bracketed keys
after the `function` keyword in a named declaration.

The Rust navigation boundary uses one-based lines and zero-based UTF-8 byte columns. The Lua adapter converts columns to each client's position encoding, and source digests guard both directions. An LSP result describes current project source, and cannot prove that a changed virtual signature type-checks.

## Normalized syntax

The language registry in `syntax/assets.rs` generates the grammar selectors and embedded query tables from one entry per language. Shared entries supply inherited queries without adding parsers. A grammar can support normalized comparison independently of declarations. JSON supplies object, sequence and field captures through this path.

`ParsedSource::units` runs the language's normalized query on first demand. JavaScript and TypeScript inherit shared ECMAScript patterns, and TSX inherits TypeScript patterns. Rust and Lua supply their own captures. A pattern binds its subject and child roles to the enclosing unit in the same match. A nested call therefore keeps its own target. The syntax crate fills in leaf and parameter roles using the grammar's fields.

Units form a preorder array. A parent index points back to the owner and `subtree_end` points just past the last descendant. The engine can skip an unchanged subtree in one step. Each unit refers to the original source by a half-open byte range. Missing or damaged nodes leave unresolved ranges, and an unavailable query yields an empty array. The engine can still compare the original text in either case.

## Syntax analysis

Native rendering and structural queries analyze complete sources without byte, line, capture, or decoration limits. The shared worker pool bounds concurrent jobs and propagates cancellation and deadlines. The syntax cache keeps up to 4,096 roots. Each root builds its declaration and import outline on first use. Commit prompt previews, commit generation, and transcript excerpts share that outline for the same source and grammar. Eviction releases cache ownership while live views retain their results. Closing source admission wakes waiters and leaves pool shutdown to the runtime. See [Git repositories](git-repositories.md#statistics-and-caches) for the shared analysis cache budgets.

`SourceAnalysis::update` looks up the successor by exact content, representation and grammar. A cache hit returns the existing root. A miss can reuse a compatible predecessor by editing a private tree copy at UTF-8 boundaries. Tree-sitter counts columns in bytes and starts a new row after LF, including in CRLF input. Each successor owns fresh lazy indexes so shifted offsets never leak into the previous result.

Attach a collector with `AnalysisPool::with_profiler` before sharing the pool. The `syntax.cache.*` phases report caller outcomes. Count actual parses with `syntax.parse`, `syntax.reparse` and `syntax.embedded`. The `syntax.edit` phase counts removed and inserted bytes. Query acquisition, normalization, declarations, lexical scopes, references and highlighting have separate measurements. Child operation IDs link worker activity to callers. Elapsed intervals can overlap, so adding them would double-count time. Measurements contain fixed labels and numerical data only.
