# Languages and syntax

Forge can compare two files without a running language server. The Rust host parses each source snapshot with Tree-sitter and shares the result across highlighting, diff analysis and planning. Those features need different information from the same tree.

## Capabilities

The [language registry](../../rust/crates/forge-syntax/src/syntax/assets.rs) associates a grammar with its file names, extensions and query packs. A query describes which syntax nodes matter to a feature. Forge compiles queries on demand, so support for one feature does not imply support for the others.

For example, JSON exposes fields and arrays for structural comparison. The diff engine can use a field's key and parent to distinguish identical values. JSON plans keep the complete configuration. Rust plans instead expose declarations and signatures while omitting executable bodies.

## Normalized syntax

The syntax layer translates grammar-specific nodes into common roles such as owners, fields and call targets. It captures each subject with its enclosing unit. In a nested call, this keeps each argument list attached to the correct target.

The [diff engine](diff-presentation.md) requests syntax for each changed side of a document pair in automatic mode. The syntax layer describes each side independently. When a query is missing or a damaged part of the tree makes a match uncertain, the engine can still compare the original lines and tokens. Exact checkpoint comparisons need only the source bytes.

## Definition lookup

Plan review sends the source digest, location and canonical language identifier to the editor. The editor checks the captured source before asking a live client for a definition. Neovim maps `tsx` to `typescriptreact` both when choosing a client and when setting up a temporary buffer. The syntax registry stays independent of editor filetypes.

## Declarations and coordinates

Hunk context has its own query pack. An edit deep inside a method can bring the unchanged method and class headers into view. A configuration edit can bring in an enclosing mapping key. The syntax layer finds the innermost captured scope and up to two ancestors in the same parse tree. The presenter includes unchanged boundary rows with their original coordinates. These rows provide context without extending the raw edit or requiring a declaration outline.

Rust, TypeScript, TSX, JavaScript, Bash, Lua, Kotlin, Go and C++ have profiles for matching renamed declarations to references in the same file. Each grammar adapter supplies scope and binding rules. For example, the Go adapter looks for a named receiver type. The C++ adapter needs explicit types for the receiver and a single argument. These checks cover a subset of method calls and cannot resolve arbitrary overloads or infer runtime types.

Rust, TypeScript, TSX, JavaScript and Lua expose source declarations. [Planning](planning.md) also supports declaration projection for Rust, TypeScript, TSX and Lua. Some projected signatures are incomplete according to the source grammar. Forge supplies temporary syntax during parsing and maps the result back to the plan. Only the authored text appears in the saved document.

Source positions use one-based lines and zero-based UTF-8 byte columns. The [editor adapter](lsp.md) converts positions for a language server. A server's answer about a live project cannot establish whether a proposed signature will compile.

## Syntax analysis

A cache identifies a parse by grammar, content and source representation. An edit can reuse the previous tree while earlier readers retain their snapshot. The new snapshot builds its own indexes so a cached offset cannot silently point into changed text. Diff consumers can attach a scoped highlight handle to a parsed root so highlight, context and injection queries run lazily per 128-row window rather than across untouched parts of the file. Eviction releases the cache's reference. Open views can continue using the snapshot until they release it.
