# Query-driven language support and declaration-anchored diffs

This plan covers three connected changes to Forge's native syntax layer in `nvim/rust/forge/crates/forge-diff`:

1. Delete every query file and code path that nothing reads.
2. Move per-language knowledge out of Rust and into per-language query files, so the Rust code handles declarations, imports, and visibility through one generic vocabulary.
3. In Status, local walkthroughs, and saved source diffs, cut each comparison at the boundaries of declarations the matcher pairs. Pull request review keeps its existing line matcher.

Paths are relative to the repository root unless they start with `query/`, `src/`, or `tests/`, which are relative to `nvim/rust/forge/crates/forge-diff/`. Line numbers describe the tree at commit `d553d697`.

The [Decisions](#decisions) section records the scope and the fixtures that verify it.

## Problem

### Most bundled query files are never loaded

`forge-diff/query/` contains 153 `.scm` files. The Rust loader requests `highlights`, `locals`, `diff_context`, and `injections` for each grammar at `src/syntax/tree.rs:284-290`. The declaration projector separately includes three `design.scm` files at `src/syntax/declaration.rs:220-245`.

The table shows where the 153 files stand.

| Group | Files | Status |
| --- | ---: | --- |
| `highlights` and `injections` | 57 | Loaded and consumed |
| `diff_context` | 6 | Loaded and consumed by `src/syntax/context.rs` |
| `design` | 3 | Loaded by `declaration.rs`, bypassing the shared loader |
| `locals` | 20 | Loaded and run on every parse, but no code reads `SyntaxFamily::Local` |
| `folds`, `indents` | 50 | Never loaded |
| `parent`, `aerial`, `textobjects`, `diff_inventory` | 13 | Never loaded |
| `hlsl/highlights`, `hlsl/injections`, `html_tags/injections`, `wesl/highlights` | 4 | Unreachable through `inherits:` or any language |

Following the loader from all 26 registered grammars reaches 63 highlight, injection, and diff-context files. The three directly included design files bring the total to 66 useful assets, leaving 87 to remove. The 20 `locals.scm` files also cost a query pass on every parse for captures nobody reads.

A second copy of nine queries lives in `nvim/lua/forge/queries/`. Its only consumer is `compute_hunk_context_async` in `nvim/lua/forge/git/git_data.lua:347`. Two paths reach that function, and neither is live. The first starts at `require("forge").get` (`nvim/lua/forge/init.lua:241`), a Trouble-style source entry point that no Trouble mode in `nvim/lua/plugins/trouble.lua` registers and nothing else calls. The second starts at `diff_render.build_fancy_diff_rows`, whose one live caller, `nvim/lua/forge/views/harness/check_review.lua:52`, passes no filename, which disables the context lookup at `nvim/lua/forge/render/diff_render.lua:320`.

### Language knowledge is spread across hand-written tree walkers

The query files exist so the Rust code would not need to know each language. In practice only `src/syntax/context.rs` is query-driven. The other modules walk the syntax tree themselves and match literal node-kind strings such as `"function_item"` or `"export_statement"`.

The table lists the modules and an estimate of how much of each encodes language knowledge. The estimates come from reading each file and are approximate.

| Module | Lines | Language-specific (est.) | Computes |
| --- | ---: | ---: | --- |
| `src/syntax/structure.rs` | 631 | 330 | Declaration list: name, kind, signature, extent, visibility |
| `src/syntax/declaration.rs` | 1327 | 500 | Body-free plan projection, formatting, surrogate parsing |
| `src/syntax/visibility.rs` | 617 | 330 | Which rows the Public filter shows |
| `src/syntax/declaration_contract.rs` | 364 | 110 | Planned versus implemented declaration contract |
| `src/syntax/declaration_summary.rs` | 302 | 45 | Added, modified, and removed declaration counts |
| `src/syntax/declaration_fold.rs` | 109 | 25 | Foldable container bodies in plan review |
| `src/syntax/declaration_calls.rs` | 1173 | 700 | Callable owners, parameters, return types |
| `src/syntax/declaration_index.rs` | 1591 | 1300 | Symbols, imports, references for plan validation |
| `src/syntax/context.rs` | 155 | 0 | Scope label for a diff hunk, from `diff_context.scm` |

Four of these keep their own copy of the same node-kind lists: `structure.rs::visit`, `declaration_contract.rs::collect`, `visibility.rs::item`, and `declaration.rs::retained`. Several also decide separately which comments and attributes belong to a declaration.

Capability gates are duplicated too. `DeclarationOverview::language` (`declaration.rs:153`), `DeclarationIndex::extract_timed` (`declaration_index.rs:162`), `DeclarationVisibility::from_source` (`visibility.rs:62`), `DeclarationFolding::analyze` (`declaration_fold.rs:33`), and the agent LSP tool (`crates/forge-harness/src/tools/lsp/service.rs:300`) each hold a different hard-coded language list.

Adding a language today means editing each walker. Adding one for a single capability means finding which walkers that capability passes through.

### Dead code sits beside the live code

About 700 lines of `declaration_calls.rs` extract call sites from function bodies. They run only when `DeclarationCalls::from_tree` receives `declarations == false`, which only `DeclarationOverview::extract_with_calls` passes, and its one caller is `crates/forge-harness/examples/plan_navigation_fixture.rs:46`. `DeclarationCall`, `DeclarationCallKind`, and `DeclarationCallable.call` have no production reader.

`DeclarationIndex` computes `field_shape`, `no_std`, `library_reference`, and `type_reference`, and nothing reads them. `no_implicit_prelude`, `external_module`, and `path_reference` are read and stay.

### A line diff can attribute lines to the wrong declaration

Forge computes its own diff. `compute_hunks` (`src/raw.rs:108`) runs the histogram matcher from `gix-imara-diff` over the whole file and emits one `RawHunk` per run of changed lines. Git is not involved until `git apply` receives a patch that Forge wrote.

A line matcher has no notion of structure. It keeps whichever lines match, even when they moved from one function into another. Extracting four lines of `a` into a new `helper` produces this from `compute_hunks` today:

```diff
 fn a() {
     setup();
+    helper();
+    finish();
+}
+
+fn helper() {
     x1();
     x2();
     x3();
     x4();
-    finish();
 }
```

The diff is correct as text and wrong as structure. The four `x` lines moved into `helper`, yet they appear as unchanged context, so they belong to `a` on the old side and to `helper` on the new side. One hunk adds the tail of `a` together with the head of `helper`. Staging the declaration `helper` from this diff cannot produce valid code, because `helper`'s body is not part of any hunk. Status stages one declaration through `EditSelection::capture_scoped` (`src/edit.rs:121`), which cuts hunks along declaration ownership and fails with `EditError::AmbiguousScope` when it cannot.

The simpler case, where a function is inserted and the matcher could pair its closing brace with a neighbour's, already comes out right. The `postprocess_lines` indentation heuristic in `gix-imara-diff` slides such hunks onto the blank-line boundary. The [Evidence](#evidence) section records both results.

Plan review already avoids the problem. `FileDiff::new` (`crates/forge-harness/src/plan/review_diff.rs:139`) calls `compute_anchored_hunks` (`src/raw.rs:140`) with cut points from `DeclarationAlignment::compare`. Status, pull request review, and saved diffs use the plain matcher.

## Goals and non-goals

Goals:

- Every `.scm` file under `forge-diff/query/` is reachable from a production query consumer. A test reports the path of an unreachable asset.
- A language's syntax knowledge lives in `query/forge/<language>/`. The declaration modules stop matching node-kind strings and stop branching on `SyntaxLanguage`.
- Each syntax capability follows from the query files a language ships. Complete configuration documents keep their own admission and validation through `ConfigurationFormat`.
- In a partitioned comparison, every raw hunk stays between consecutive paired boundaries on each side. A declaration present on one side only can share unchanged lines with another construct.
- Output for Rust, TypeScript, TSX, JavaScript, and Lua stays identical through the declaration migration, except for the changes listed under [Deliberate behavior changes](#deliberate-behavior-changes). Recorded outputs prove it.

Non-goals:

- Staging by Visual line selection, and unifying `PatchTarget` around a single `EditSelection`. Those change the write path and are a separate plan.
- A structural or token-level diff in the style of difftastic.
- Pairing renamed declarations. A declaration whose identity changed stays unpaired.
- Cross-file name resolution through queries. Module graphs, Cargo dependencies, and TypeScript module resolution stay in code.
- Declaration queries for languages the walker does not support today. Python and Slang keep `diff_context.scm` only.
- `src/syntax/outline.rs`. It serves all 26 grammars through field-name conventions for commit-message excerpts and has no per-language declaration branch to remove.
- Plan review's own alignment in `crates/forge-harness/src/plan/review_alignment.rs`.
- The Neovim runtime query overrides in `nvim/queries/`. Neovim, aerial.nvim, and the text-object plugins read them.

## Prior art

Dividing a file by named declarations and running a line-based algorithm inside each is established under the name semistructured merge.

- [FSTMerge and jFSTMerge](https://github.com/xuwenyu2018/jFSTMerge) match nodes that share an identifier and merge their contents textually. A language plugs in through a declarative grammar annotation. Methods match by signature, classes and fields by name.
- [weave](https://github.com/Ataraxy-Labs/weave) and [sem](https://github.com/ataraxy-labs/sem) extract entities with tree-sitter and match them by name, type, and scope. Both fall back to line-level handling for unsupported files.
- [Mergiraf](https://mergiraf-docs.statichost.eu/architecture.html) parses with tree-sitter and matches trees with GumTree. It runs a line-based merge first and falls back to it when a revision does not parse.
- [Git's `--anchored`](https://git-scm.com/docs/diff-options/2.45.0) lets a caller name lines the matcher must keep aligned. The [indent heuristic](https://lore.kernel.org/all/5776A29F.4020609@alum.mit.edu/) by Michael Haggerty chooses among equivalent hunk positions by indentation, which is what `postprocess_lines` implements.
- [difftastic](https://difftastic.wilfred.me.uk/) diffs syntax trees for display. Its output cannot be applied as a patch, and it falls back to a line diff past a graph-size limit or on parse errors.

For query-driven language support:

- [Zed's `outline.scm`](https://zed.dev/docs/extensions/languages) describes each language's outline with `@item`, `@name`, `@context`, and `@annotation` captures. The editor code is generic over them.
- [Tree-sitter's `tags.scm`](https://tree-sitter.github.io/tree-sitter/4-code-navigation.html) uses `@definition.<kind>` and `@reference.<kind>` with an inner `@name`. The grammar crates for Rust, TypeScript, JavaScript, C, C++, Lua, and Python pinned in the workspace each ship one.
- aerial.nvim's `aerial.scm` uses `@symbol`, `@name`, and `(#set! "kind" "Function")`.

The design takes the capture-plus-property shape from aerial and Zed, and the divide-then-line-diff structure from semistructured merge.

## Evidence

A scratch program outside the repository linked the crate versions pinned in `nvim/rust/forge/Cargo.lock` and checked the two claims this plan rests on. It is not part of the change.

The first check used `tree-sitter` 0.27.0 with `tree-sitter-rust` 0.24.2, `tree-sitter-typescript` 0.23.2, and `tree-sitter-lua` at revision `db16e765`. The Rust, Lua, and TypeScript declaration drafts and the original six-pattern Rust import draft compiled and captured the expected nodes on small samples. The probe exercised `#set!` with a bare key, `#not-any-of?`, optional captures, and negated fields. Forge evaluates its own `#has-parent?` and `#not-has-parent?` predicates in `CompiledQuery::accepts` (`src/syntax/query.rs:116`).

The Tree-sitter CLI also compiled the expanded Rust import draft against the pinned Rust 0.24.2 grammar. It captured the direct path in `use root::Direct`, both ordinary leaves in `use a::{b, c}`, and the group prefixes, aliased name, `self`, and glob in `use a::{b, c::{d as e, self}, *}`. Phase 5 verifies the composed paths and metadata against the existing index.

The second check ran `Diff::compute(Algorithm::Histogram)` with `postprocess_lines` from `gix-imara-diff` 0.2.5, once over whole files and once over the ranges between paired declaration boundaries.

| Case | Whole file | Cut at paired declarations |
| --- | --- | --- |
| Insert `fn b` between `a` and `c`, equal brace indentation | One hunk holding exactly `b` | Same |
| Append a method whose body equals its neighbour's | One hunk holding exactly the method | Same |
| Extract four lines of `a` into a new `helper` | `+5 -1`. One hunk adds `a`'s tail and `helper`'s head. `helper`'s body is context. | `+8 -4`. `a` loses four lines and gains one. `helper` is one whole addition. |
| Move `a`'s body into a new `a_inner` before `a`, and make `a` delegate | `+5 -1`. `fn a` appears renamed to `fn a_inner`. | `+8 -4`. `a_inner` is one whole addition. `a`'s body changes. |
| Insert a function whose body has a blank line into a gap holding one blank line | Not applicable | One hunk holding the whole function |
| Insert a Lua function beside an equal top-level `if` block | Not applicable | One hunk holding the whole function |

The cuts correct attribution in the two extraction examples. The inserted declarations also came out whole in these samples. A different Lua edit illustrates the limit. Between two unchanged functions, replace only the opening `do` of a top-level block with `local function helper()`. The body and closing `end` are byte-identical, so the matcher can pair them as context. Phase 3 exercises this case through scoped staging.

## Design

### Per-language directory

Each supported language owns one directory. The presence of a file grants a capability.

```text
query/
  manifest.json
  upstream/<language>/highlights.scm      nvim-treesitter, unmodified
  upstream/<language>/injections.scm      nvim-treesitter, unmodified
  repository/<language>/highlights.scm    copies of nvim/queries overrides
  local/algorithm/highlights.scm
  forge/<language>/language.toml          constants no query can express
  forge/<language>/declarations.scm       named things and their structure
  forge/<language>/imports.scm            import statements and their parts
  forge/<language>/references.scm         plan index bindings, scopes, namespaces, and references
  forge/<language>/diff_context.scm       hunk scope labels (unchanged)
  forge/<language>/design.scm             plan-projection bodies and values
```

`language.toml` holds per-language constants that are data, not structure. `forge-diff` already depends on `toml` and `serde`, so the loader parses each file once into a static `LanguageSpec`. Every field replaces a literal that is in Rust today.

| Field | Rust value, Lua value | Replaces |
| --- | --- | --- |
| `filetype` | `"rust"`, `"lua"` | `DeclarationOverview::filetype`, `declaration.rs:145` |
| `path_separator` | `"::"`, `"."` | `structure.rs:37,108`, `declaration_calls.rs:250`, `crates/forge-harness/src/plan/calls.rs:310` |
| `name_separator` | `["::"]`, `[".", ":"]` | The first-segment split at `structure.rs:593` |
| `default_visibility` | `"private"`, `"unknown"` | The final arms at `structure.rs:556,625` |
| `doc_line_prefix` | `["///", "//!", "/**", "*", "#["]`, `["---"]` | The scan at `structure.rs:428-434` |
| `signature_trim_suffix` | `[]`, `["end"]` | `structure.rs:407-413` |
| `comment_line_prefix` | `["///", "//!", "//"]`, `["---", "--"]` | `declaration.rs:567` |
| `block_close` | `"}"`, `"end"` | `crates/forge-harness/src/plan/calls.rs:475` |
| `keyword` | Reserved words | `crates/forge-harness/src/plan/references.rs:816-821` |

A new module `src/syntax/language.rs` owns the lookup.

- `LanguageSpec::of(language: SyntaxLanguage) -> Option<&'static LanguageSpec>` returns the parsed constants.
- `LanguageQueries::of(language) -> &'static LanguageQueries` returns the compiled `declarations`, `imports`, `references`, and `design` queries, each `Option`. It compiles through `CompiledQuery`, so Forge's predicates work in every Forge query. `design.scm` bypasses them today.
- `SyntaxLanguage::supports(capability: LanguageCapability) -> bool` replaces the five hard-coded language lists. `LanguageCapability` has the variants `Declarations`, `Imports`, `References`, and `PlanProjection`. A capability holds when its query file exists and compiles.

`DeclarationOverview::supports(path)` admits a path when `ConfigurationFormat::for_path(path)` succeeds or its source language supports `PlanProjection`. The configuration branch validates the complete document, projects the original text verbatim, and supplies `ConfigurationFormat::name` as the inspection filetype. Keep the existing highlighting map for admitted configurations, including the JSON grammar for JSONC. XML project files and `.gitignore` have an inspection filetype even without a native grammar. JavaScript can supply declarations to Status and the agent LSP tool while remaining outside declaration planning.

The declaration queries compile on first use, apart from the highlight queries. Today a query that fails to compile is cached as an error and fails every parse for that language for the life of the process (`tree.rs:544-555`, propagated at `tree.rs:290`). A declaration query that fails to compile logs its error once and turns its capability off, and highlighting keeps working. The test `every_registered_query_compiles` keeps such a query from shipping.

`SyntaxLanguage::grammar` stays a Rust `match`, because a grammar is a linked C symbol. Adding a language still needs one Cargo dependency and one arm there.

`diff_context.scm` stays its own query kind. It is already generic, it runs on every injected tree where the declaration list covers only the root tree, it labels scopes that are not declarations such as `use_declaration`, and it joins names with `.` in every language.

### Capture vocabulary for `declarations.scm`

A declaration query produces records and annotates them. Capture names starting with `_` are helpers, which the loader already drops.

| Capture | Required | Meaning |
| --- | :---: | --- |
| `@declaration` | Yes | The node that defines a named thing. One record per distinct node. |
| `@declaration.name` | Yes | The node whose text is the name. |
| `@declaration.body` | No | The body. The signature ends where it starts. |
| `@declaration.value` | No | An initializer. The signature ends where it starts when no body is captured. |
| `@declaration.owner` | No | A wrapper whose extent replaces the node's, such as an `export_statement`. When several patterns capture one, the widest wins. |
| `@declaration.prefix` | No | A node whose text, up to the declaration's start, is prepended to the signature, such as the `const` of a `lexical_declaration`. |
| `@declaration.receiver` | No | The type a method belongs to, for callable owner paths. |
| `@declaration.return` | No | The return type node. |
| `@parameter.name`, `@parameter.type` | No | One pair per parameter, inside the declaration's range. |
| `@annotate` | No | A node equal to an existing `@declaration` node. The pattern contributes properties and captures only. A node with no record is ignored. |
| `@visibility.of` | No | The name of the same-file declaration whose visibility decides whether the Public filter shows this one. |
| `@module.export` | No | A name the module exports through a separate statement. |

Properties attach with `#set!`. When several patterns match the same node, the pattern that appears later in the file wins, regardless of the order in which tree-sitter reports the matches.

| Property | Values | Replaces |
| --- | --- | --- |
| `role` | `function`, `method`, `type`, `interface`, `implementation`, `module`, `field`, `variant`, `constant`, `binding`, `macro` | Kind-literal matches downstream, such as `is_review_type` (`structure.rs:186`) and the binding check at `src/semantic_view.rs:326` |
| `callable` | flag | The callable kind list at `structure.rs:442-455` |
| `container` | flag | Namespace-only kinds at `structure.rs:57,123` |
| `visibility` | `public`, `internal`, `private`, `structural`, `unknown`, `inherit` | `structure.rs:526-631` |
| `members` | `public`, `inherit` | Implicitly public members of traits, interfaces, classes, and enums |
| `fold` | `open`, `closed` | `declaration_fold.rs:58-70,100` |
| `identity` | `signature` | Trait implementations named by signature tokens, `declaration_summary.rs:80-85` |
| `entry` | flag | The Rust `main` exemption at `semantic_view.rs:334` |
| `test` | flag | Test-gated items, `visibility.rs:235-246` |
| `plan` | flag | Kinds admitted only for plan signatures, `structure.rs:300,319-324`. The extractor skips these patterns unless the caller asks for plan signatures. |

### Draft declaration queries

The three drafts below compile against the pinned grammars. Running them against the walker for parity is the first step of phase 2.

The Rust draft covers every kind the walker selects at `structure.rs:284-300`. `const_item` and `static_item` capture no value, because the walker keeps the initializer in their signature.

```scm
; query/forge/rust/declarations.scm
; A later pattern overrides an earlier pattern's properties on the same node.

(function_item
  name: (identifier) @declaration.name
  body: (block) @declaration.body
  (#set! role "function")
  (#set! callable)) @declaration

(function_signature_item
  name: (identifier) @declaration.name
  (#set! role "function")
  (#set! callable)) @declaration

(struct_item
  name: (type_identifier) @declaration.name
  body: (_)? @declaration.body
  (#set! role "type")) @declaration

(enum_item
  name: (type_identifier) @declaration.name
  body: (enum_variant_list) @declaration.body
  (#set! role "type")
  (#set! members "inherit")
  (#set! fold "closed")) @declaration

(enum_variant
  name: (identifier) @declaration.name
  body: (_)? @declaration.body
  (#set! role "variant")) @declaration

(trait_item
  name: (type_identifier) @declaration.name
  body: (declaration_list) @declaration.body
  (#set! role "interface")
  (#set! members "inherit")) @declaration

(impl_item
  type: (_) @declaration.name
  body: (declaration_list)? @declaration.body
  (#set! role "implementation")
  (#set! container)
  (#set! visibility "structural")
  (#set! identity "signature")) @declaration

(mod_item
  name: (identifier) @declaration.name
  body: (declaration_list)? @declaration.body
  (#set! role "module")
  (#set! container)) @declaration

(type_item
  name: (type_identifier) @declaration.name
  (#set! role "type")) @declaration

(const_item
  name: (identifier) @declaration.name
  (#set! role "constant")) @declaration

(static_item
  name: (identifier) @declaration.name
  (#set! role "constant")) @declaration

(field_declaration
  name: (field_identifier) @declaration.name
  (#set! role "field")) @declaration

(macro_definition
  name: (identifier) @declaration.name
  (#set! role "macro")) @declaration

; A member of a trait implementation has no visibility of its own.
(impl_item
  trait: (_)
  body: (declaration_list (_) @annotate)
  (#set! visibility "unknown"))

; The Public filter shows an implementation when its type is visible.
(impl_item
  type: [(type_identifier) @visibility.of
         (generic_type type: (type_identifier) @visibility.of)]) @annotate

; Explicit modifiers come last so they win.
((_ (visibility_modifier) @_modifier) @annotate
  (#eq? @_modifier "pub")
  (#set! visibility "public"))

((_ (visibility_modifier) @_modifier) @annotate
  (#eq? @_modifier "pub(self)")
  (#set! visibility "private"))

((_ (visibility_modifier) @_modifier) @annotate
  (#not-any-of? @_modifier "pub" "pub(self)")
  (#set! visibility "internal"))

((function_item name: (identifier) @_name) @annotate
  (#eq? @_name "main")
  (#has-parent? @annotate source_file)
  (#set! entry))
```

Lua needs the capture that reaches across statements. A function is public when the module returns its table, which no single-node pattern can see.

```scm
; query/forge/lua/declarations.scm

(function_declaration
  name: (_) @declaration.name
  body: (_)? @declaration.body
  (#set! role "function")
  (#set! callable)) @declaration

(variable_declaration
  (assignment_statement
    (variable_list . (_) @declaration.name)
    (expression_list . (_) @declaration.value))
  (#set! role "binding")
  (#set! visibility "private")) @declaration

(variable_declaration
  (variable_list . (_) @declaration.name)
  (#set! role "binding")
  (#set! visibility "private")) @declaration

((assignment_statement
  (variable_list . (_) @declaration.name)
  (expression_list . (_) @declaration.value)
  (#set! role "binding")) @declaration
  (#not-has-parent? @declaration variable_declaration))

(field
  name: (_) @declaration.name
  value: (_) @declaration.value
  (#set! role "field")
  (#set! visibility "inherit")) @declaration

; A binding whose value is a function is callable, and its signature ends at that body.
(variable_declaration
  (assignment_statement
    (expression_list . (function_definition body: (_)? @declaration.body)))
  (#set! callable)) @annotate

((function_declaration name: (identifier)) @annotate
  (#set! visibility "public"))

((function_declaration "local") @annotate
  (#set! visibility "private"))

(chunk
  (return_statement
    (expression_list (identifier) @module.export)))

(chunk
  (return_statement
    (expression_list
      (table_constructor
        (field value: (identifier) @module.export)))))
```

JavaScript and TypeScript share a base in `query/forge/ecma/declarations.scm`, the way the upstream highlight queries do. `typescript/declarations.scm` starts with `; inherits: ecma` and adds the TypeScript-only kinds. `tsx/declarations.scm` contains only `; inherits: typescript`. `query::source` already resolves both (`query.rs:250-264`). The draft below shows the wrapper and visibility patterns.

```scm
; query/forge/typescript/declarations.scm (excerpt)

(function_declaration
  name: (identifier) @declaration.name
  body: (statement_block) @declaration.body
  (#set! role "function")
  (#set! callable)) @declaration

(class_declaration
  name: (type_identifier) @declaration.name
  body: (class_body) @declaration.body
  (#set! role "type")
  (#set! members "public")) @declaration

(interface_declaration
  name: (type_identifier) @declaration.name
  body: (interface_body) @declaration.body
  (#set! role "interface")
  (#set! members "public")) @declaration

(method_definition
  name: (_) @declaration.name
  body: (statement_block) @declaration.body
  (#set! role "method")
  (#set! callable)) @declaration

(method_signature
  name: (_) @declaration.name
  (#set! role "method")
  (#set! callable)) @declaration

(variable_declarator
  name: (identifier) @declaration.name
  value: (_)? @declaration.value
  (#set! role "binding")) @declaration

(variable_declarator
  value: [(arrow_function body: (_) @declaration.body)
          (function_expression body: (_) @declaration.body)]
  (#set! callable)) @annotate

(lexical_declaration . (variable_declarator) @annotate .) @declaration.owner

(export_statement
  declaration: (_) @annotate
  (#set! visibility "public")) @declaration.owner

(export_statement
  declaration: (lexical_declaration (variable_declarator) @annotate)
  (#set! visibility "public"))

(export_statement
  declaration: (lexical_declaration . (variable_declarator) @annotate .)) @declaration.owner

((method_definition (accessibility_modifier) @_access) @annotate
  (#eq? @_access "private")
  (#set! visibility "private"))

((method_definition (accessibility_modifier) @_access) @annotate
  (#eq? @_access "protected")
  (#set! visibility "internal"))

((method_definition name: (private_property_identifier)) @annotate
  (#set! visibility "private"))
```

### Capture vocabulary for `imports.scm`

Import handling exists in four places that this plan migrates: `visibility.rs:253` with `is_lua_import` at `visibility.rs:585`, the grouping at `declaration.rs:878`, and `rust_import`, `typescript_import`, and `lua_imports` in `declaration_index.rs`.

| Capture | Meaning |
| --- | --- |
| `@import` | The whole import statement |
| `@import.tree` | The root of a nested import, as in a Rust `use` argument |
| `@import.source` | The module path or string |
| `@import.name` | One ordinary leaf path or the path bound by an alias |
| `@import.alias` | The local name bound to it |
| `@import.namespace` | A namespace binding, as in `import * as x` |
| `@import.glob` | A wildcard |
| `@import.group`, `@import.path` | A nested group and its prefix, for Rust `use a::{b, c::{d}}` |
| `@module`, `@module.name` | A module declaration that selects another file, as in `mod child;` |

The Rust draft captures ordinary leaves directly under a `use_declaration` or a `use_list`. An alias supplies its own leaf, and a group supplies a prefix for its descendants.

```scm
; query/forge/rust/imports.scm

(use_declaration argument: (_) @import.tree) @import

(use_declaration
  argument: [(identifier) (scoped_identifier) (crate) (self) (super) (metavariable)] @import.name)

(use_list
  [(identifier) (scoped_identifier) (crate) (self) (super) (metavariable)] @import.name)

(scoped_use_list
  path: (_)? @import.path
  list: (use_list) @import.group)

(use_as_clause
  path: (_) @import.name
  alias: (identifier) @import.alias)

(use_wildcard) @import.glob

(extern_crate_declaration
  name: (identifier) @import.name) @import

(mod_item
  name: (identifier) @module.name
  !body) @module
```

Within each `@import.tree`, emit one import per ordinary name, aliased name, or glob, in source order. Compose its path from enclosing group prefixes, outermost first, and the leaf text. Preserve the walker's handling of a terminal `self`, explicit aliases, glob prefixes, and the position of the complete leaf. For `use a::{b, c::{d as e, self}, *}`, the index must contain `a::b`, `a::c::d` bound as `e`, `a::c` bound as `c`, and a glob rooted at `a`.

### Captures for the plan reference index

`DeclarationIndex` includes bindings that plan validation needs and Status never presents as declarations. In `references.scm`, capture an index binding with `@symbol` and its name token with `@symbol.name`. Use these patterns for generic type parameters, TypeScript mapped-type bindings, and other index-only symbols. The index merges facts for an existing declaration by node identity. Only `declarations.scm` contributes records to `SyntaxHandle::declarations`.

Use independent `type_namespace`, `value_namespace`, and `macro_namespace` properties so a symbol can occupy several namespaces. Mark parameter bindings with `parameter`. Capture scope owners with `@scope` and references with `@reference.type`, `@reference.value`, or `@reference.macro`. Preserve the existing synthetic scope ordinals, visibility, conditionality, source order, and positions. Phase 5 compares complete index records, including module and member-owner evidence, before retiring the walker.

### Rules the extractor reproduces

`src/syntax/extract.rs` replaces `structure.rs::visit`. The table lists every rule the walker applies at `structure.rs:274-483` and how the extractor reproduces it, so the parity run has a checklist.

| Walker rule | Mechanism |
| --- | --- |
| Kinds selected per language | One `@declaration` pattern per kind |
| Plan-only kinds (`associated_type`, `function_signature`, `enum_assignment`, enum-body `property_identifier`) | Patterns carrying `(#set! plan)` |
| A Lua `assignment_statement` inside a `variable_declaration` is skipped | `#not-has-parent?` on the pattern |
| Name from the `name` field, the `type` field of an `impl_item`, or the first name in a Lua statement | `@declaration.name` |
| A node without a name yields no record, and its children keep the outer parent | A pattern that requires `@declaration.name` does not match |
| Body from the `body` field or the first body-kind child | `@declaration.body` |
| Signature ends at the body, at the body of a function value, or at a declarator's value | `@declaration.body`, then `@declaration.value`, then the node's end |
| Signature text trimmed of trailing `;`, `,`, `=`, with whitespace collapsed | Generic normalization |
| A `variable_declarator` signature is prefixed with its declaration keyword | `@declaration.prefix` |
| A Lua function signature drops its trailing `end` | `spec.signature_trim_suffix` |
| Visibility per language | `visibility` and `members` properties, `@module.export`, `spec.default_visibility` |
| `line` and `column` come from the name node | Generic |
| Extent comes from the wrapper found by `declaration_owner` (`outline.rs:146`) | The widest `@declaration.owner` |
| `start_line` extends upward over documentation and attribute lines | `spec.doc_line_prefix` |
| `callable` from eight kinds or a function value | `callable` property |
| `syntax_valid` is false when the extent has an error or a missing node | Generic |
| `end_line` and the `range_*` fields come from the node, not the wrapper | Generic |
| `parent` is the nearest enclosing declaration, and `depth` counts them | Range containment |
| A declaration with attached documentation starts its bytes at that line's start | Generic |

### Generic extraction

The extractor runs the declaration query once and derives everything else from ranges. `ParsedSyntax` caches the result in a `OnceLock`, so `SyntaxHandle::declarations` stops re-walking the tree on each call as it does today (`structure.rs:234`). The same function serves `DeclarationOverview::review_symbols`, which parses plan text without a `SyntaxHandle` and asks for plan signatures.

```text
Algorithm extract_declarations(tree, source, query, spec, plan_signatures)

records ← ordered_map(key = node_identity)
annotations ← []
exports ← set()
for each found in accepted_matches(query, tree.root, source)
    properties ← pattern_properties(query, found.pattern)
    if "plan" in properties and not plan_signatures
        continue
    for each name in captured(found, "module.export")
        insert(exports, text(name, source))
    node ← captured_one(found, "annotate")
    if node ≠ none
        append(annotations, (node, found, properties))
        continue
    node ← captured_one(found, "declaration")
    if node = none or captured_one(found, "declaration.name") = none
        continue
    record ← records[node] or new_record(node)
    merge(record, found, properties, order = found.pattern)
    records[node] ← record
for each (node, found, properties) in annotations
    if node in records
        merge(records[node], found, properties, order = found.pattern)

ordered ← sort(values(records), by = (node(record).start ascending, node(record).end descending))
open ← []
for each record in ordered
    while open is not empty and node(last(open)).end ≤ node(record).start
        remove_last(open)
    record.parent ← last(open) or none
    record.depth ← length(open) + 1
    append(open, record)
for each record in ordered
    record.start_line ← extend_over_leading_lines(extent(record), source, spec.doc_line_prefix)
    record.signature ← normalized_signature(record, source, spec.signature_trim_suffix)
    record.visibility ← resolve_visibility(record, exports, spec)
return ordered
```

`merge` keeps, for each property, the value from the highest pattern index, and keeps the widest `@declaration.owner`. `extent(record)` is that owner's range when present and the `@declaration` range otherwise.

`resolve_visibility` applies one fixed order, which is the only visibility logic left in Rust. Records sort parents first, so a parent's visibility is final before its children resolve.

```text
Algorithm resolve_visibility(record, exports, spec)

if first_segment(record.name, spec.name_separator) in exports
    return "public"
declared ← record.property["visibility"]
if declared not in [none, "inherit"]
    return declared
parent ← record.parent
if declared = "inherit" and parent ≠ none
    return parent.visibility
if parent ≠ none and parent.property["members"] = "public"
    return "public"
if parent ≠ none and parent.property["members"] = "inherit"
    return parent.visibility
return spec.default_visibility
```

`SourceDeclaration` keeps its current fields, including `kind` as the raw `node.kind()` string. The agent LSP tool serializes that field (`tools/lsp/service.rs:330`) and `DeclarationInventory::from_syntax` builds identities from it (`semantic_view.rs:315`), so leaving it unchanged keeps both stable. The record gains `role`, the property flags, and the `@visibility.of` name.

### What each module becomes

The table maps each current walker onto the generic records. "Generic remainder" is code that no longer names a language.

| Module | Reads from the query | Generic remainder |
| --- | --- | --- |
| `structure.rs` | `declarations` | Qualified names with `spec.path_separator`, `resolve_symbol` |
| `declaration_fold.rs` | `fold` property, `@declaration.body` | The row checks against `spec.block_close` |
| `declaration_contract.rs` | `role`, `visibility`, `members`, `container` | Token signatures, attribute accumulation, scope nesting |
| `declaration_summary.rs` | `role`, `identity`, `imports` | Token streams and counting |
| `visibility.rs` | `visibility`, `@visibility.of`, `test`, `entry`, `imports` | Row marking, the eight filter modes, empty-container collapse |
| `declaration_calls.rs` | `@declaration.receiver`, `@declaration.return`, `@parameter.*` | Owner paths with `#N` ordinals, `protected_regions` |
| `declaration.rs` | `declarations`, `imports`, `design` | Formatting, wrapping, position mapping |
| `declaration_index.rs` | `declarations`, `imports`, `references` | Scope ordinals, nested import composition |
| `semantic_view.rs` | `role`, `entry` | Unchanged otherwise |

`context.rs` and `outline.rs` do not change.

### Deliberate behavior changes

The migration changes these outputs on purpose. Each shows up as a reviewed difference in a recorded fixture.

- **TSX filetype.** `DeclarationOverview::filetype` returns `SyntaxLanguage::name()`, which is `"tsx"`. `forge.lsp.source.select_client` (`nvim/lua/forge/lsp/source.lua:214`) compares that with each client's `filetypes`, where Neovim uses `typescriptreact`, so a plan's definition lookup into an unopened `.tsx` file finds no server. `tsx/language.toml` sets `filetype = "typescriptreact"`.
- **Lua fields of a private table.** The walker reports `unknown` for a field of a table that is neither exported nor public (`structure.rs:612-626`). `inherit` reports `private`. `DeclarationInventory` already treats such a field as private through its parent (`semantic_view.rs:339-342`), so only the agent LSP tool's text changes.
- **Documentation prefixes per language.** The walker applies one prefix list to every language (`structure.rs:428-434`), so a Rust declaration absorbs a preceding line that starts with `---`. Each `language.toml` lists only its own prefixes.
- **One leading-trivia rule.** `declaration_contract.rs`, `visibility.rs`, and `declaration.rs` each decide which preceding comments and attributes belong to a declaration. They adopt the extractor's `start_line`. Their recordings are regenerated in the commit that moves each one.
- **Hunk boundaries and counts.** Phase 3 changes both where a consumer uses the partitioned matcher and the line diff crossed a paired boundary.

Two behaviors that look inconsistent are kept, because each is a different consumer of the same data. The Public filter keeps showing `internal` declarations along with `public` ones, which is what `visibility.rs:307` does today. Rust enums keep folding closed and TypeScript enums open, now through the `fold` property.

### What stays language-specific

Some logic cannot move to a query, and the plan isolates it.

- **Grammar entry points.** `SyntaxLanguage::grammar` links C symbols.
- **Pre-parse repair.** `declaration_surrogate` (`declaration.rs:723-845`) rewrites body-free plan text so it parses, inserting ` {}` for TypeScript and ` end` or ` = nil` for Lua. `project_public_macros` (`declaration_index.rs:1282`) patches `pub macro` to `fn`. These run before any tree exists. They move behind a `PlanSurrogate` trait in `src/syntax/plan_surrogate.rs` with one implementation per language.
- **Text synthesis.** The Lua projection rewrites `local f = function(...)` as `local function f(...)` and flattens table constructors into qualified names (`declaration.rs:1132-1150,1264-1299`). A query finds the parts, and code builds the text, also behind `PlanSurrogate`.
- **Cross-file resolution.** `crates/forge-harness/src/declaration/{mod,typescript,sources,exposure}.rs` implement Rust module trees, Cargo dependencies, and TypeScript module resolution. `plan/references.rs` maps Lua and TypeScript module paths to files. Queries supply per-file facts to these, and the resolvers stay.
- **The Algorithm grammar.** `src/syntax/algorithm.rs` parses one fixed pseudocode language and is not part of the multi-language surface.
- **Commit-excerpt outline.** `src/syntax/outline.rs` recognizes scopes in any grammar through the `body`, `name`, and `parameters` fields.

### Declaration-anchored diff

Consumers listed under [Call sites](#call-sites) request declaration matching when both source versions have matching syntax handles. The worker partitions on valid, ordered declaration pairs and uses `compute_hunks` when it finds no usable boundary.

Each raw hunk lies between two consecutive cut points on both sides. Lines moved across those cuts become removals and additions. Inside a gap the histogram matcher can reuse lines from an unpaired construct. In the Lua block-to-function case, selecting only `helper` must return `EditError::AmbiguousScope` before publishing a staged edit. The removed `do` has no declaration owner and the incoming function shares its body with that block. Selecting the complete raw hunk can still apply the transformation. The Rust extract-function fixture covers the successful scoped case where the entire helper is available as an addition.

#### Pairing

`ordered_declarations` (`src/declaration_change.rs:112`) pairs declarations by identity, keeps the longest chain whose order agrees on both sides, and drops any pair that overlaps an earlier one. Run over a whole file, it drops a method inside a paired `impl` block because the method overlaps its parent, so only the outermost level produces cut points. Most Rust functions live inside an `impl`, which makes a single flat pass insufficient for Status.

The partition runs the same function over one sibling group at a time and recurses into each pair.

```text
Algorithm DeclarationPartition::between(old_syntax, new_syntax, budget)

language ← language(old_syntax)
if language(new_syntax) ≠ language or not supports(language, Declarations)
    return none
old ← semantic_boundaries(old_syntax, budget)
new ← semantic_boundaries(new_syntax, budget)
anchor ← []
pair_children(anchor, old_parent = none, new_parent = none, old, new, budget)
if anchor is empty
    return none
return DeclarationPartition(language = language, anchor = anchor)

Algorithm pair_children(anchor, old_parent, new_parent, old, new, budget)

check(budget)
old_children ← children_of(old, old_parent)
new_children ← children_of(new, new_parent)
for each pair in ordered_declarations(old_children, new_children)
    before ← clamp(old_children[pair.old_index].lines, within = lines(old_parent))
    after ← clamp(new_children[pair.new_index].lines, within = lines(new_parent))
    append(anchor, LineAnchor(old = before.start, new = after.start))
    pair_children(anchor, old_children[pair.old_index], new_children[pair.new_index], old, new, budget)
    append(anchor, LineAnchor(old = before.end, new = after.end))
```

`semantic_boundaries` returns the declarations that `DeclarationInventory::from_syntax` classifies as semantic (`semantic_view.rs:323-333`): valid syntax, and no plain binding inside a callable. Cut points therefore match the declaration targets Status offers. Identity is the parent path plus kind and name, built by one shared function that `DeclarationInventory` also calls.

`match_declarations` (`declaration_change.rs:86`), which `ordered_declarations` calls, pairs an identity only when it occurs exactly once on each side. Overloads and repeated owners stay unpaired, and so do their children.

The anchors come out non-decreasing on both sides, which is the precondition `compute_anchored_hunks` checks at `raw.rs:153`. A child's range lies inside its parent's, the clamp enforces that for attached documentation lines, and the overlap filter inside `ordered_declarations` removes siblings that share a line. The work is one sort and one longest-chain pass per sibling group, O(n log n) over all declarations, with no limit on declaration count.

#### Cutting

`compute_anchored_hunks` already diffs each range between consecutive anchors separately and reports hunks in whole-file coordinates. It gains one fast path: when a range's old and new bytes are equal, it emits nothing without tokenizing. In a large file with a local edit, most paired declarations are unchanged and skip the matcher.

`compute_partitioned_hunks(source, partition, budget)` checks the work budget between ranges and preserves the cause of a decreasing or out-of-range anchor (`SourceError::InconsistentMetadata`). Plan review continues to use its existing `compute_anchored_hunks` entry point.

#### Engine and cache

`DiffEngine` (`src/engine.rs:54`) holds one matcher, `compute: Arc<dyn Fn(SourcePair) -> RawDiff>`, and `AnalysisKey` (`src/cache.rs:10`) identifies a result by the two source identities. A partitioned result for the same two sources is a different answer, so the key has to say which matcher produced it.

- `DiffRequest` gains `matcher: DiffMatcher`. `Lines` carries no syntax. `Declarations` carries the two immutable syntax handles for the admitted worker.
- `AnalysisKey` gains `MatcherKey::Lines` or `MatcherKey::Declarations(language)`. The key identifies the requested comparison strategy. Exact source identities and grammar determine the result, including the empty-partition fallback. Identical bytes parsed as TypeScript and JavaScript have different declaration keys.
- `DiffEngine::compare_with_syntax` selects the request from the source identities, grammar, and presence of a registered declaration query. This metadata is available before query compilation or extraction. `compare_admitted` checks the completed cache, joins an existing job, or reserves a worker for that key.

```text
Algorithm DiffEngine::compare_with_syntax(source, old, new, priority)

matcher ← DiffMatcher::Lines
if handles_match_sources(old, new, source) and language(old) = language(new)
    if has_registered_query(language(old), "declarations")
        matcher ← DiffMatcher::Declarations(old = old, new = new)
request ← DiffRequest(source = source, priority = priority, matcher = matcher)
return compare(request)

Algorithm compute_admitted_comparison(source, matcher, budget)

check(budget)
if matcher = DiffMatcher::Lines
    return compute_hunks(source)
partition ← DeclarationPartition::between(matcher.old, matcher.new, budget)
check(budget)
if partition = none
    return compute_hunks(source)
return compute_partitioned_hunks(source, partition, budget)
```

Only the admitted worker performs first-use query compilation, declaration extraction, and pairing for the comparison. Use the existing `WorkBudget` during query traversal, between sibling groups and diff ranges, and before publication. Publish only complete declaration lists into the syntax handle's cache. Propagate cancellation and deadlines through the existing engine errors. An invalid anchor returns `EngineError::Partition`. Missing or incompatible handles select `Lines` directly. If the worker finds no usable pair or the declaration query is unavailable, it computes the ordinary diff in the same job and caches it under the requested declaration key.

A `RawHunkId` digests the two source identities and the hunk's byte ranges (`raw.rs:257-298`). A hunk that both matchers produce has the same identity under both.

#### Call sites

The table assigns a matcher to every place that computes a diff. Each assignment follows from what the call site does with the result.

| Call site | Matcher | Reason |
| --- | --- | --- |
| `StatusService::load`, `crates/forge-status/src/service.rs:1426` | `compare_with_syntax` | Status file bodies, where staging happens |
| Optimistic re-render, `crates/forge-status/src/mutation.rs:1232` | `compare_with_syntax` with cached handles | Body shown after a staged edit |
| `queue_context` task, `crates/forge-status/src/mutation.rs:1334` | `compare_with_syntax` | Body once syntax for a predicted source arrives |
| `crates/forge-review/src/service/file.rs:518` | `Lines` | PR review derives inline comment targets from the displayed line diff |
| `crates/forge-review/src/walkthrough/review.rs:432` | `compare_with_syntax` | Local worktree walkthrough excerpts have no GitHub comment targets |
| `src/saved_projection.rs:357` | `compare_with_syntax` | Saved diffs hold sources in memory and offer declaration targets |
| `crates/forge-status/src/source.rs:91` | `Lines` | LFS display content has no syntax |
| `crates/forge-status/src/mutation.rs:1127` | `Lines` | Projected line counts for files that may not be loaded |
| `crates/forge-status/src/service.rs:958` | `Lines` | Whole-file discard of a collapsed file selects every hunk |
| `crates/forge-status/src/mutation.rs:2075` | `Lines` | Re-diff of an applied edit, which selects every hunk |
| `crates/forge-git/src/snapshot/stats.rs:146,161` | `Lines` | Counts for every changed file, computed without parsing |
| `src/runtime/commit_message/context.rs:265` | `Lines` | Prompt excerpts for every changed file |
| `crates/forge-harness/src/checkpoint/capture.rs:554` | `Lines` | Unified text output |
| `crates/forge-harness/src/tools/repository/scope.rs:426` | `Lines` | Agent tool output with no declaration targets |
| `crates/forge-harness/src/plan/revision.rs:158` | `Lines` | Plan revision patches |
| `crates/forge-git/src/writer.rs:1655`, `src/edit.rs:214`, `src/patch.rs:415` | `Lines` | Internal re-diffs of an applied edit |
| `crates/forge-harness/src/plan/review_diff.rs:139` | Unchanged | Plan review keeps its own anchoring |

Wherever a call site selects every hunk of its result, any valid diff yields the same patch, so the cheaper matcher is correct.

`inline_anchor` turns a displayed removal into a left-side PR comment target. When GitHub retains a moved line as context, it only accepts that context on the right side within its patch. Phase 3 keeps the existing PR matcher and tests that declaration-only removals introduce no new left-side targets. A future switch requires validating each candidate side and line against GitHub's patch for the reviewed revision. [GitHub review comment parameters](https://docs.github.com/en/rest/pulls/comments#create-a-review-comment-for-a-pull-request)

#### Status flow

`StatusService::load` acquires the two sources, parses both, and then requests one diff.

```text
Algorithm StatusService::load(repository, record, section, prepared, projected)

generation ← repository.generation()
if projected ≠ none
    source ← projected_sources(projected, section)
else
    source ← lfs_diff_sources(record, section)
    if source = none
        source ← verified_prepared_or_current_sources(repository, record, section, prepared)
language ← diff_language(record.path, source)
(old_syntax, new_syntax, diagnostic) ← analyze_both(source, language)
analysis ← compare_with_syntax(source, old_syntax, new_syntax, Visible)
if projected = none and repository.generation() ≠ generation
    fail("status body source generation changed")
return (analysis, old_syntax, new_syntax, diagnostic)
```

Load a prepared source through `PreparedAnalysis::load` so repository verification still applies. A direct `Lines` request can reuse the statistics cache entry. A declaration request that discovers an empty partition inside the worker can produce an equal result under a separate key. For an LFS display pair, `diff_language` returns no language and `analyze_both` skips syntax. The final generation check covers LFS, prepared, and freshly acquired sources alike. Projected sources retain their existing admission path.

Status already waits for syntax before the first body chunk, so the user-visible ordering of an expansion does not change.

A staged edit takes a different path, because Status publishes its predicted body before Git runs and before anything has parsed the predicted index contents. That path keeps its speed:

1. The optimistic re-render at `mutation.rs:1227-1240` looks up cached syntax handles first, which it does today at lines 1245-1252, and calls `compare_with_syntax` with whatever it finds. A predicted source has no cached handle, so the body renders from `Lines` at once.
2. `queue_context` (`mutation.rs:1313`) parses the missing side in the background, as it does today.
3. The spawned task calls `compare_with_syntax` with both handles before `adopt_context` (`mutation.rs:1388`) takes the document lock, and passes the result in `PreparedContext.analysis`. `adopt_context` already replaces the body, takes the header counts from the analysis (`mutation.rs:1436`), and maps targets through `preserve_identity`.

Between steps 1 and 3 the body shows the plain diff, which is what it shows today. Hunks that both matchers produce keep their identities across the swap. A hunk that changes shape loses its cursor and selection continuity, because `preserve_identity` (`mutation.rs:1816`) maps only equal edits.

The projected-count request at `mutation.rs:1127` stays on `Lines`. The body goes through `compare_with_syntax` and shares the count result when it requests the same line-matcher key.

#### Counts and stored links

A partitioned diff is not always the smallest diff. The extract-function case reports `+8 -4` where the plain diff reports `+5 -1`. Every body install for an editable source therefore sets the file's header counts from the body's analysis. The two mutation paths already do (`mutation.rs:1253-1258,1436-1440`). The initial install at `service.rs:758-770` gains the same `retain_statistics` call. A collapsed file keeps the statistics pass's count.

Status question links key on a hunk's change fingerprint, side, and offset (`crates/forge-status/src/diff_view.rs:552-586`). A hunk whose shape changes stops matching, and its discussion stays in the timeline without drawing inline. That is the documented behavior for a rewritten hunk.

## Decisions

Each row closes a question raised while preparing this plan.

| Question | Decision | Basis |
| --- | --- | --- |
| Do the 20 `locals.scm` files go? | Yes, in phase 1 | Nothing reads `SyntaxFamily::Local`. The reference index excludes executable bodies (`declaration_index.rs:77`), so no later phase needs local scopes. |
| Is `require("forge").get` used? | No. It goes in phase 1 with everything only it reaches. | No Trouble mode registers a Forge source, and no file in the repository calls it. |
| Does `ReviewDeclarationInventory::counts` have a caller? | Yes. It stays. | `crates/forge-harness/src/plan/design.rs:202` |
| Does anything depend on raw node-kind strings? | `SourceDeclaration.kind` and the `{parent}/{kind}:{name}` identity stay as they are | The LSP tool serializes `kind`, and identities pair declarations |
| Do header counts follow the body? | Yes, for editable sources, on every body install | Two of three install paths already do this |
| Are renamed declarations paired? | No | A changed identity would need a similarity guess. The range keeps its line diff. |
| Is the `.tsx` filetype a bug? | Yes. `language.toml` fixes it. | `select_client` compares against `typescriptreact` |
| Does `diff_context.scm` merge into `declarations.scm`? | No | It covers injected trees and non-declaration scopes, and it needs no Rust change |
| Does `design.scm` merge into `declarations.scm`? | No. It moves to the shared loader. | It marks `arrow_function` and `function_expression`, which are not declarations |
| Do Python and Slang get declaration queries? | No | The walker does not support them, so no parity baseline exists |
| Does `outline.rs` migrate? | No | Migrating it would drop commit-excerpt scopes for languages without a declaration query |
| What can Status stage for an unpaired declaration? | A scoped edit with unambiguous ownership. The Lua block-to-function fixture rejects a helper-only selection with `AmbiguousScope`. | The gap matcher can retain lines shared with the old block as context |
| Which matcher do PR files use? | Keep `Lines` in phase 3 | Inline comments address a line and side of GitHub's patch |
| Does a staged edit wait for a parse? | No. The body swaps matchers when syntax arrives. | `adopt_context` already rebuilds the body at that point |
| Does the statistics pass change? | No | `Lines` results stay shared through `PreparedAnalysis` |
| Does plan review move to the hierarchical partition? | No | Its diff runs over body-free plan text and works today |
| Which matcher do saved diffs use? | `compare_with_syntax` | `SavedDiffProjection` holds its sources and projections in memory only |
| Which declarations produce cut points? | The ones `DeclarationInventory` treats as semantic | Cut points then match Status's declaration targets |
| Does Forge consume upstream `tags.scm`? | No. It is a reference when writing queries. | No body, wrapper, or visibility captures, and the JavaScript file uses predicates `CompiledQuery` rejects |
| What proves a bundled query is used? | Traverse the production loader from supported grammars and consumer kinds, then compare the reached paths with the directory | A registered HLSL highlight can have no reachable root |

## Phases

Each phase lands on its own, in order, with a passing `rust-build` after its final edit. `rust-lint` runs clippy with `-D warnings`, so Rust code that loses its last caller cannot stay in the tree.

Two rules order the deletions. Phase 1 removes only what has no reader today and none in any later phase. Everything else is removed as the last step of the phase that retires its final reader, after that phase's recorded outputs pass. Phase 6 holds the removals that have the weakest test coverage and the final checks.

### Phase 1: remove what nothing reads

This phase changes no behavior.

Delete 87 query files under `nvim/rust/forge/crates/forge-diff/query/`:

- `upstream/<language>/folds.scm` for `c`, `c_sharp`, `cpp`, `css`, `cue`, `ecma`, `glsl`, `hlsl`, `html`, `javascript`, `json`, `jsx`, `latex`, `lua`, `markdown`, `nu`, `python`, `query`, `rust`, `slang`, `toml`, `tsx`, `typescript`, `vim`, `wgsl`, `yaml` (26 files).
- `upstream/<language>/indents.scm` for `c`, `cpp`, `css`, `cue`, `ecma`, `glsl`, `hlsl`, `html`, `html_tags`, `javascript`, `json`, `jsx`, `lua`, `markdown`, `nu`, `python`, `query`, `rust`, `slang`, `toml`, `tsx`, `typescript`, `wgsl`, `yaml` (24 files).
- `upstream/<language>/locals.scm` for `c`, `c_sharp`, `cpp`, `cue`, `ecma`, `glsl`, `hlsl`, `html`, `javascript`, `json`, `lua`, `python`, `query`, `rust`, `slang`, `toml`, `tsx`, `typescript`, `vim`, `yaml` (20 files).
- `upstream/hlsl/highlights.scm`, `upstream/hlsl/injections.scm`, `upstream/html_tags/injections.scm` (3 files). The `upstream/hlsl/` directory is then empty and goes too.
- `repository/json/parent.scm`, `repository/lua/parent.scm`, `repository/rust/{aerial,parent,textobjects}.scm`, `repository/tsx/{parent,textobjects}.scm`, `repository/typescript/{aerial,parent,textobjects}.scm`, `repository/wesl/highlights.scm` (11 files).
- `forge/{rust,tsx,typescript}/diff_inventory.scm` (3 files).

Delete on the Lua side:

- `nvim/lua/forge/queries/{javascript,python,rust,slang,tsx,typescript}/diff_context.scm` and `nvim/lua/forge/queries/{rust,tsx,typescript}/diff_inventory.scm` (9 files).
- `nvim/lua/forge/query_runtime.lua`.
- `nvim/lua/forge/render/diff_tree.lua`, which nothing requires.

Change in Rust:

- `src/syntax/assets.rs`: remove 85 `QUERY_ASSET` entries, leaving 63. Those are every entry of kind `folds` (25), `indents` (23), `locals` (20), `parent` (5), `diff_inventory` (3), `textobjects` (3), and `aerial` (2), plus `hlsl` highlights and injections, `html_tags` injections, and `wesl` highlights.
- `src/syntax/tree.rs`: remove `SyntaxFamily::Local`, the `"locals"` row at line 286, and its cache slot at lines 538-543.
- `src/syntax/declaration_calls.rs`: remove `DeclarationCall`, `DeclarationCallKind`, the `call` field of `DeclarationCallable`, the `declarations` parameter of `from_tree`, and the body extraction it guarded: `populate`, `calls`, `expression_type`, `call_name`, `member_access`, `receiver_name`, `shadowed_target`, `invocation_target`, and `reference_token`. Remove the `call` field first. The compiler's dead-code errors then name every function that only fed it.
- `src/syntax/declaration.rs`: remove `extract_with_calls` (line 172).
- `src/syntax/mod.rs:25`: drop the `DeclarationCall` and `DeclarationCallKind` re-exports.
- `crates/forge-harness/examples/plan_navigation_fixture.rs:46`: call `DeclarationOverview::extract` and `DeclarationCalls::extract`.
- `src/syntax/declaration_index.rs`: remove `FieldShape`, `fn field_shape`, and the fields `field_shape`, `no_std`, `library_reference`, and `type_reference`, with the scans that fill them at lines 64-75, 218, and 228-230. Update the `field_shape: None` initializer at `crates/forge-harness/src/plan/references.rs:1303`.
- `query/forge/rust/design.scm`: remove the unused `@design.signature` line.
- `query/manifest.json`: remove the 87 entries, leaving 63.

Change in Lua:

- `nvim/lua/forge/init.lua`: remove the `query_runtime` require at lines 147-148 and `M.get` at lines 237-249.
- `nvim/lua/forge/git/git_data.lua`: remove the `query_runtime` require at line 21, the `clear_context_cache` call at line 329, `compute_hunk_context_async` (347-399), `status_placeholder_hunk` (571), `snapshot_status_hunk_list` (593), `snapshot_file_stat_by_path` (617), `snapshot_tracked_item_list` (638), `append_untracked_items` (694), `collect_items_from_git` (741), and the `M._collect_items_from_git` export (770).
- `nvim/lua/forge/render/syntax_engine.lua`: remove the `ts_context_cache` table (33), `clear_context_cache` (39), `context_cache_entry` (51), `context_cache` (57), `hunk_context_from_trees` (240-410), `cached_hunk_context` (418-444), `hunk_context_label` (492), and the exports at lines 1056, 1057, and 1059.
- `nvim/lua/forge/render/diff_render.lua`: remove `context_for_line` (319-327) and `context_pending` (273, 752). The call at line 375 passes a resolver that returns `nil`, which is what it receives today. Phase 6 removes the consumers of that value.
- `.rulesync/skills/neovim-lua-dev/references/architecture.md:130`: replace the `_collect_items_from_git` example with a surviving override seam, then regenerate with `rulesync generate`.

Change in the migration inventory:

- `nvim/rust/forge/migration.toml`: `nvim/tools/check_forge_migration.nu` fails with `Completed gate has an incomplete relocation` when a recorded destination is missing. Give each affected entry `mode = "replacement"` and a destination that exists:
  - The six `queries/<language>/diff_context.scm` entries (from line 299) point to `nvim/rust/forge/crates/forge-diff/query/forge/<language>/diff_context.scm`.
  - The three `queries/<language>/diff_inventory.scm` entries point to `nvim/rust/forge/crates/forge-diff/src/syntax/structure.rs`.
  - The `query_runtime.lua` entry (line 380) points to `nvim/rust/forge/crates/forge-diff/src/syntax/query.rs`.
  - The `diff_tree.lua` entry (line 452) points to `nvim/lua/forge/render/diff_component.lua`.

Add:

- Refactor `query::source` to assemble text from the ordered assets selected by its existing resolver. Give each asset its bundled relative path. The test `bundled_queries_are_reachable` starts at each member of `SyntaxLanguage::ALL` with the kinds requested by the production consumers. It collects the paths selected by that same resolver, including inherited assets and repository replacement or extension rules. Compare that set with every `query/**/*.scm` file on disk and report the path differences. In phase 1 only, include the three exact directly consumed design paths for Rust, TypeScript, and Lua.
- Exercise the reachability comparison with a registered HLSL highlight that has no root, a shadowed upstream asset, and an inherited base reached through a supported grammar. The first two must be reported as unreachable and the base must be counted. Run these cases in memory.

Verification: `cargo nextest run --cargo-profile dev --locked -p forge-diff`, the same for `forge-harness` with the `plan::` filter, `nu .forge/checks/lua-tests.nu --affected` with the changed Lua paths, `lua-language-server --check nvim/lua/forge`, `nu nvim/tools/check_forge_migration.nu`, `rust-lint`, then `rust-build`. The syntax tests that pass through real queries are `tests/semantic_display.rs:502` for `diff_context` and `tests/saved_projection.rs:106` for highlights.

### Phase 2: language registry and the declaration query

Add:

- `src/syntax/language.rs` with `LanguageSpec`, `LanguageQueries`, `LanguageCapability`, and `SyntaxLanguage::supports`.
- `src/syntax/extract.rs` with `extract_declarations` and `resolve_visibility`.
- `query/forge/{rust,typescript,tsx,javascript,lua}/language.toml` (5 files).
- `query/forge/ecma/declarations.scm` and `query/forge/{rust,typescript,tsx,javascript,lua}/declarations.scm` (6 files).
- `query/forge/tsx/design.scm` containing `; inherits: typescript`, so TSX stops borrowing the TypeScript file through `include_str!`.
- `QUERY_ASSET` entries for the 6 declaration files and the 4 design files, a `LANGUAGE_SPEC_ASSET` table for the 5 `language.toml` files, and 15 matching `query/manifest.json` entries.
- `tests/fixtures/declarations/{rust,typescript,tsx,javascript,lua}/` holding source samples and their recorded declaration lists. Each sample includes one case per row of the walker-rule table.
- `every_registered_query_compiles` compiles the resolved source for every supported grammar and reachable kind. `capability_follows_query_files` verifies the grammar capabilities, including JavaScript declarations without plan projection.
- Test configuration admission through `DeclarationOverview::supports`, inspection through `filetype` and `language`, and projection through `extract`. Cover `.gitignore`, an XML project file, commented JSONC (including `tsconfig.json`), TOML, and YAML. Assert the filetype, optional grammar, and byte-for-byte output. Invalid configuration must still report the format's validation error.
- Tests in `src/syntax/extract.rs`: `declarations_match_recording` per language, `later_pattern_overrides_property`, `annotation_without_declaration_is_ignored`, `widest_owner_wins`, `export_capture_makes_a_private_binding_public`, `plan_patterns_need_plan_signatures`.

Parity procedure, before any consumer switches:

1. Land the extractor beside the walker with a temporary test that runs both over the fixtures and over the crate's own `src/**/*.rs`, in both the source mode and the plan-signature mode, and asserts equal `SourceDeclaration` lists.
2. Fix the queries until the only differences are the deliberate changes.
3. Record the extractor's output as the committed fixtures.

Change:

- `src/syntax/structure.rs`: `declarations` calls `extract_declarations`. `SyntaxHandle::declarations` returns the cached list as `Arc<[SourceDeclaration]>`, and its callers at `semantic_view.rs:311`, `structure.rs:107`, and `tools/lsp/service.rs` follow. `review_symbols` passes `plan_signatures = true`. The separator choices at lines 37 and 108 read `spec.path_separator`. The kind lists at lines 43-64 and 120-125 read `role` and `container`.
- `src/syntax/declaration.rs`: route `query()` through `LanguageQueries::of(language).design`. Preserve `ConfigurationFormat::for_path` admission, validation, inspection filetype, and the existing optional highlighting grammar. For source plans, select the grammar via `SyntaxLanguage::for_path`, require `PlanProjection`, and read `spec.filetype`.
- `src/syntax/declaration_fold.rs`: replace the language gate (33-38) and the container lists (58-70, 100) with the `fold` property.
- `src/semantic_view.rs:326-338`: use `role == "binding"` and the `entry` flag.
- `crates/forge-harness/src/tools/lsp/service.rs:300-312`: replace the language list with `supports(LanguageCapability::Declarations)`.
- Extend `bundled_queries_are_reachable` to the declaration and design consumers. Resolve the four design roots through the production loader, including TSX inheritance, and remove the three direct-include paths from the test. Add roots for the import and reference consumers when they land in phases 4 and 5.

Remove, as the last step:

- `structure.rs`: `visit` (274-483), `first_name` (490), `lua_value` (506), `visibility` (526-631), and `is_review_type` (186).
- The temporary parity test.

Verification: the `forge-diff` and `forge-harness` suites, the agent LSP fixtures listed in `nvim/contributing/forge/verification-by-area.md`, and the plan review editor fixtures. Any host payload recording under `nvim/lua/forge/tests/fixtures/protocol/` that the Lua visibility change reaches is re-recorded and reviewed in the same change.

### Phase 3: declaration-anchored diff

Add:

- `DeclarationPartition`, `DeclarationPartition::between`, `pair_children`, and the shared identity function in `src/declaration_change.rs`.
- `compute_partitioned_hunks` in `src/raw.rs`.
- `DiffMatcher`, `MatcherKey`, `EngineError::Partition`, and `DiffEngine::compare_with_syntax` in `src/engine.rs` and `src/cache.rs`.
- Tests in `src/raw.rs`:
  - `partition_bounds_every_hunk`, which asserts for each fixture pair that no hunk has an anchor strictly inside its old or new line range.
  - `extract_function_keeps_moved_lines_out_of_context`, which asserts the two hunks from the Evidence table: old `2..6` to new `2..3`, and old `8..8` to new `5..12`.
  - `partitioned_diff_reproduces_the_new_source`, which applies all hunks to the old bytes for each fixture pair.
  - `decreasing_anchor_is_rejected`.
- Tests in `src/declaration_change.rs`: `nested_pairs_produce_ordered_anchors`, `reordered_siblings_fall_out_of_the_chain`, `invalid_syntax_is_never_paired`, `repeated_identity_stays_unpaired`, `siblings_on_one_line_do_not_overlap`, `bindings_inside_callables_are_not_anchors`.
- Engine tests cover distinct line and declaration keys, grammar-specific declaration keys, and the line result cached under a declaration key when nothing pairs. Using the existing worker boundary, verify that simultaneous requests for one key share one computation, a cache hit avoids it, and cancellation during partition work publishes no partial result.
- In `tests/semantic_display.rs`, select `helper` through `EditSelection::capture_scoped` in both fixtures. The Rust extraction applies the whole helper and preserves the old `a`. For the Lua fixture, place the top-level `do` block between unchanged named functions, replace its opening line, and keep its body and `end` byte-identical. Assert a header-only raw change, `AmbiguousScope` for the helper alone, and exact new bytes when applying the complete raw change.
- In Status, exercise the final generation check for LFS display, verified prepared, and freshly read sources. A changed generation rejects the result before body or count installation. Also cover the existing projected-source exception and the generation and source-identity checks in `adopt_context`.
- In PR review, use the extract-function sources and a fixed remote patch that retains the moved lines as context. Assert through file projection that the old moved lines acquire no left-side comment targets and a genuine changed row keeps its expected target. The local walkthrough test can use the same sources to verify its declaration-aligned excerpt.

Change:

- `src/raw.rs`: `compute_anchored_hunks` gains the equal-bytes fast path.
- `src/cache.rs`: add the requested matcher to `AnalysisKey`. The engine derives it before lookup and admission. Snapshot statistics and the isolated plan-review cache retain their existing construction paths. Update the test constructors alongside them.
- `src/engine.rs`: carry syntax handles in the declaration request and pass the matcher and the job's `WorkBudget` to worker computation. A cache hit or a joining caller never extracts declarations or constructs a partition.
- `crates/forge-status/src/service.rs`: `load` follows the algorithm above, and the initial install at lines 758-770 calls `retain_statistics`.
- `crates/forge-status/src/source.rs`: `diff_language` takes a `SourcePair`.
- `crates/forge-status/src/mutation.rs`: the optimistic re-render and the `queue_context` task call `compare_with_syntax`, and the projected-count result stops serving as the body's analysis.
- `crates/forge-review/src/service/file.rs`: select `DiffMatcher::Lines` for the existing PR file comparison and preserve its inline target projection.
- `crates/forge-review/src/walkthrough/review.rs`: the syntax join at lines 445-459 moves above the diff at line 431.
- `src/saved_projection.rs`: the syntax loop at lines 365-383 moves above the diff at line 356.
- `examples/measure_raw.rs`: gains a partitioned mode, so both matchers can be timed on the same file.

Remove, as the last step:

- `crates/forge-status/src/source.rs`: `analysis` (76-114).

Verification: the `forge-diff`, `forge-status`, `forge-review`, and `forge-git` suites, `nu .forge/checks/lua-tests.nu --suite status`, and the Status editor fixture `status::diff_question_uses_active_timeline_and_follows_change`. Host payload recordings that contain hunk rows are re-recorded and reviewed in the same change.

### Phase 4: migrate the remaining declaration consumers

Add:

- `query/forge/ecma/imports.scm` and `query/forge/{rust,typescript,tsx,javascript,lua}/imports.scm` (6 files), with their `QUERY_ASSET` and manifest entries. Compile the resolved Rust query and assert leaf paths, aliases, glob flags, and positions for a direct path, `use a::{b, c}`, and the nested `self` and alias example in the import design.
- `src/syntax/plan_surrogate.rs` with the `PlanSurrogate` trait and its Rust, TypeScript, and Lua implementations.
- Recorded outputs for each module below, taken from the current code before that module changes: the Public and All filter rows from `DeclarationVisibility`, the contract differences from `DeclarationContract`, the counts from `ReviewDeclarationInventory`, the callable list from `DeclarationCalls`, and the projection text from `DeclarationOverview::extract`.

Change, one module per commit:

- `src/syntax/visibility.rs`: `Visibility::item`, `group`, and `container` read `visibility`, `@visibility.of`, `members`, `test`, and the import records.
- `src/syntax/declaration_contract.rs`: `collect` reads `role`, `visibility`, `members`, and `container`.
- `src/syntax/declaration_summary.rs`: `parse` reads `role`, `identity`, and the import records.
- `src/syntax/declaration_calls.rs`: `from_tree` reads `@declaration.receiver`, `@declaration.return`, and `@parameter.*`. `lua_annotations` reads an annotation pattern from `language.toml`.
- `src/syntax/declaration.rs`: `project_node` reads the declaration, import, and design records. `declaration_surrogate` and the Lua synthesis move into `plan_surrogate.rs`.
- `crates/forge-harness/src/plan/calls.rs:310,475` and `plan/references.rs:816-821`: read `LanguageSpec`.

Remove, as the last step of each commit:

- `visibility.rs`: the per-language arms of `item`, `group`, and `container`, `collect_types` (314-317), `is_lua_import` (585-617), and the test-attribute scan (235-246).
- `declaration_contract.rs`: the kind tables in `collect` (165-304).
- `declaration_summary.rs`: the kind literals (80-97, 168-224).
- `declaration_calls.rs`: `callable_name`, the container lists, `receiver_owner`, and `parameter_types`.
- `declaration.rs`: `retained` (998-1050), the grouping at 878-895, the attachment list at 858-865, and the kind rules in `project_node` that the records cover.

Verification: the `forge-diff` suite and the `forge-harness` `plan::` filter after each commit, then the plan review editor fixtures.

### Phase 5: symbols, imports, and references for plan validation

Add:

- Register and record provenance for `query/forge/{rust,typescript,tsx,lua}/references.scm`. Use the [plan reference index captures](#captures-for-the-plan-reference-index) for scoped bindings, namespace membership, and references.
- Record the complete post-phase-1 `DeclarationIndex` from the existing walker. Include a generic Rust declaration with a bound and a field using its type parameter, a TypeScript mapped type with a scoped binding, ordinary and nested grouped Rust imports with aliases, `self`, and globs, Lua `require` aliases, TypeScript triple-slash `path` directives, `pub macro`, and `derive` references.

Change:

- `src/syntax/declaration_index.rs`: build the new index alongside the existing walker. Compare every retained field on both outputs against the recordings, including symbol roles and namespace flags, parameter bindings, scopes, positions, imports, references, modules, member-owner evidence, and file-level flags. Preserve vector order. Verify that index-only bindings do not enter the Status or LSP declaration list. Switch `extract_timed` after parity passes. Keep nested-group composition and `derive` token-tree parsing in code, and move `project_public_macros` behind `PlanSurrogate`.
- `crates/forge-harness/src/declaration/mod.rs`: the checks `path.ends_with(".rs")` and `file.package.is_empty()` become a resolver strategy chosen by `SyntaxLanguage`. This names what exists and moves nothing to queries.

Remove, as the last step:

- `declaration_index.rs`: the role table (490-519), the visibility rules (583-620), `rust_import` (1411-1478), `typescript_import` (1480-1591), `lua_imports` (249), `lua_symbols`, `lua_symbol_walk`, and the reference kinds (1170-1198).

Verification includes the full-index recordings in `forge-diff`, the `forge-harness` `plan::` filter, and the plan review editor fixtures.

### Phase 6: final removal

This phase removes what phase 1 left without a purpose, and proves the goals hold.

The Lua diff renderer still handles a hunk context value that phase 1 made permanently `nil`. Its one live caller is `CheckReview.diff_content`. Before removing anything, add a case to `nvim/lua/forge/tests/unit/views/harness/check_review.test.lua` that records `diff_content` for a fixed multi-hunk diff. The removal must leave that output unchanged.

Remove:

- `nvim/lua/forge/render/hunk_model.lua`: the third parameter of `change_regions` (238) and the region fields `context` and `context_key`, `context_ancestor_boundary` (24), `context_ancestor_key` (32), `context_contains_line` (195), `contexts_related` (728) with its use at line 706, the table-context branch of `context_padding_lines` (488-570), the context parameter of `hidden_closing_boundary_after_change` (325), and the context parameter of `first_visible_plan_coords` (809) and `last_visible_plan_coords` (827) with their uses at lines 845-846.
- `nvim/lua/forge/render/syntax_engine.lua`: `hunk_context_scope_key`, `same_hunk_context_scope`, and `hunk_line_visible_in_context_scope`.
- `nvim/lua/forge/render/diff_render.lua`: every read of `region.context` (405, 415, 477-478, 499, 522, 664-665, 709-710) and the ancestor-boundary rows they guard.
- `nvim/lua/forge/types.lua`: `ForgeHunkTreeSitterContext` (192) and the callback field at line 181.

Then check the goals:

- `bundled_queries_are_reachable` and `every_registered_query_compiles` pass with all production consumers as roots.
- Inspect per-language dispatch in `src/syntax/`. Declaration consumers use registry lookups and captured properties. Grammar selection, configuration highlighting, and pre-parse surrogates keep the language choices described above. Calls to `SyntaxLanguage::for_path` are registry lookups.
- A search for the node-kind literals `"function_item"`, `"impl_item"`, `"export_statement"`, `"variable_declarator"`, and `"function_declaration"` in `src/syntax/` finds matches only in `plan_surrogate.rs` and `outline.rs`.
- `nu nvim/tools/check_forge_migration.nu` passes.

Verification: `nu .forge/checks/lua-tests.nu --affected` with the changed Lua paths, `lua-language-server --check nvim/lua/forge`, then `rust-build`.

## Alternatives

**Keep the walkers and add languages by hand.** This costs nothing now. Each new language keeps touching up to eight modules, and the duplicated kind lists keep drifting apart.

**Merge `diff_context.scm` and `design.scm` into `declarations.scm`.** One file per language would cover every capability. The declaration list covers only the root tree, so scope labels inside injected languages would disappear, and `design.scm` marks function expressions that are not declarations. Both would need exceptions that cost more than the nine small files.

**Slide hunks instead of partitioning.** A post-processing pass could shift each ambiguous hunk so its edges land on declaration boundaries. The indentation heuristic already does this well for insertions, as the probe shows. It cannot fix the extract-function case, where the matcher aligns lines that belong to two different declarations.

**A whole-declaration step for unpaired declarations.** Forcing the new Lua function to become a whole insertion would also require deciding which old block bytes a helper-only selection owns. Phase 3 bounds matching at paired declarations and preserves the existing ambiguous-scope error for that selection. The user can apply the complete raw change.

**Parse before publishing a staged edit.** Waiting for the predicted source to parse would avoid showing the plain diff first. It would put a parse on the path Status keeps instant, and `adopt_context` already rebuilds the body when syntax arrives.

**Structural diff.** Matching unnamed nodes requires a tree-edit search that is heuristic and expensive, and both difftastic and Mergiraf keep a line-based fallback for that reason. A wrong match in a viewer misleads. A wrong match when staging commits the wrong code.

## Risks and mitigations

- **Parity regressions in the declaration migration.** Plan review, Status staging, and the agent LSP tool all read the declaration list. The walker and extractor run side by side until their outputs match on fixtures and on the crate's own source, and recorded outputs guard each later module.
- **A query that does not compile.** Declaration queries compile apart from highlight queries, and `every_registered_query_compiles` runs for every language and kind.
- **Pattern order changes meaning.** A reordered query file changes which property wins. Each query file states the rule in its header comment, and the recorded fixtures catch a reorder.
- **Duplicate or stale analysis.** The request key coalesces work before partition construction. The worker checks its budget before publishing, and Status verifies the source generation after the last asynchronous read or comparison.
- **A body that changes shape after a staged edit.** The swap in `adopt_context` can move hunk boundaries a moment after the optimistic body appears. It happens only where the two matchers disagree, and the same rebuild already replaces the body's syntax at that point.
- **Larger diffs.** A partitioned diff reports more changed lines when code moves between declarations. Headers follow the loaded body, and `nvim/docs/forge/commands.md` states that an expanded file's counts describe Forge's diff.
- **Untested Lua removal.** The legacy renderer has no unit tests of its own. Phase 6 records `CheckReview.diff_content` before removing its dead branches.

## Compatibility and rollback

No persisted format changes. Declaration identities, plan text, and saved projections stay as they are, so `storage::state::VERSION` does not change. The analysis cache, the syntax cache, and `SavedDiffProjection` live in memory only.

Phase 3 changes raw hunk boundaries for supported languages. Stored Status question links whose hunk changed shape stay in the timeline without drawing inline. No reader can misinterpret old state.

To roll back declaration matching in phase 3, have `compare_with_syntax` request `Lines` for every caller. This restores both ordinary hunk placement and reuse of the line-matcher cache key.

## Documentation

Each document changes in the phase named beside it.

- `nvim/contributing/forge/architecture/languages.md`: phase 1 removes the sentences about `nvim/lua/forge/queries/` and `query_runtime.lua`. Phase 2 replaces the capability table and the "Parsers and queries" section with the per-language directory, the capture vocabulary, and the list of what stays in Rust.
- `nvim/contributing/forge/adding-language.md`: phase 2 describes source capabilities and complete configuration admission. Phases 4 and 5 add import-leaf capture and full-index parity requirements.
- `nvim/contributing/forge/updating-tree-sitter.md`: phase 1 drops the Lua query directory from the asset table. Phase 2 changes step 4 to compare `node-types.json` with the query files.
- `nvim/contributing/forge/architecture/diff-presentation.md` and `architecture/status.md`: phase 3 describes worker admission, paired boundaries, ambiguous scoped selections, matcher swaps, header counts, and the source-generation check.
- `nvim/contributing/forge/architecture/pull-request-review.md`: phase 3 records why commentable PR files use the line matcher and what remote side-and-line validation a future switch requires.
- `nvim/docs/forge/commands.md`: phase 3 notes that an expanded file's counts follow its loaded diff.
