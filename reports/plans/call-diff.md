# Call Diff for Forge branch review

## What ships

Add a collapsed, navigation-only **Call Diff** section to `:ForgeBranchDiff` and `:ForgeBranchDiffFile`. Place it immediately above **Unviewed Changes** and **Viewed Changes**, below the comparison identity. The section answers “which calls did this branch introduce or remove, and where do they lead?” It compares the same resolved base commit and stage-zero Git index as the source diff. It is not a third presentation mode or a separate buffer.

The unit of change is a **caller-to-callee relationship**, not a file, declaration signature, line, or execution path. A function can change substantially without changing whom it calls. Conversely, an unchanged call expression can resolve to a different function after an import changes. File headings and line counts alone do not describe either case.

Start with TypeScript and TSX direct calls and constructors. They cover the motivating Parquet review and exercise aliases, relative imports, barrels, methods, constructors, callbacks, and unresolved receiver types. Keep graph and presentation types independent of language. Add other languages after a language adapter can meet the same evidence and navigation requirements. Do not silently interpret unsupported sources as containing no changes.

## User experience

Opening BranchDiff adds one folded heading. Do not compute a count to put on that heading. Opening it requests changed caller roots. A root expands to its changed outgoing calls. Expanding one of those calls can reveal the callee's outgoing calls, including unchanged context, across file boundaries. Thus a removed call to a factory can be followed into the constructors it used to invoke. No file groups interrupt the chain.

The indented column contains function names, qualified only as needed for clarity. Use the existing fold affordance. A muted **left-aligned `file:line` gutter**, padded on the right, identifies the definition for each row. Compute width in display cells for the window. Use the shortest unambiguous repository-relative suffix, preserving the filename and line on narrow windows. Never parse an identity from the displayed label. A resize must not change row targets, selection, or folds.

Illustrative expanded excerpt from `pl-fileset`, for `main` versus the index. The uncolored mockup intentionally omits the change styling:

```text
                                    │ ▾ Call Diff
parquetUtils.ts:142                  │   ▾ getParquetLayerInfo
createFileProvider.ts:16             │     ▾ createFileProvider
UrlsFileProvider.ts:31               │       new UrlsFileProvider
PortalParquetFileProvider.ts:32      │       new PortalParquetFileProvider
PortalParquetLayerFileProvider.ts:45 │       new PortalParquetResourcesFileProvider
ParquetRangeProvider.ts:38           │     ▸ new ParquetRangeProvider
parquetUtils.ts:263                  │     ▸ datasetSourceConfig
parquetUtils.ts:172                  │     ▸ completeParquetLayerInfo
```

In the real buffer, the removed factory edge and its removed constructor edges use the existing ForgeStatus/`forge-diff-view` removal highlights. Added edges use the existing addition highlights. Context edges use the existing context style. **Do not insert literal `[+]`, `[-]`, `ADDED`, or `REMOVED` labels, or define a second diff palette.** Pass semantic change kinds to the shared presenter. Keep the change kind in row metadata so UI behavior does not depend on the user's colorscheme. The sample's line numbers illustrate definition positions in the inspected snapshots, not fixed fixture expectations.

The tree is caller-first, not a reverse “find callers” list. Indentation means “contains a call to,” not “always runs next.” Siblings in a switch can be alternatives. A callback registration does not prove that the callback ran. For example, `ParquetSource.load` can contain a `watch` callback that calls `reload`, but registering `watch` is not a synchronous call to `reload`. Show the lexical callback owner without inventing a dispatch edge.

### Input contract

Use the existing commands and show their actual configured keys in help. The defaults are `Tab` for expand/collapse and `Enter` for navigation. `Enter` on a resolved row opens its **definition** in the matching captured source. Use base bytes for a removed edge and index bytes for an added or unchanged edge. Constructor rows target the explicit constructor when available. Do not substitute the current worktree file just because the path exists. Record the jump only after successfully resolving the target, and support jump-back to the same expanded tree and cursor position.

Call Diff rows have no Git hunk, line-selection, Viewed mark, or discussion target. `S`, `U`, `J`, discard, stash, Ignore, Ask, and Request Changes must not fall through to the nearest source row. Apply the same rule to the folded heading, gutter, loading row, diagnostics, and continuation rows. **Reject the entire Visual operation if its range touches both Call Diff and source rows**, in either direction, before opening a confirmation or issuing a write RPC. Check the original range before filtering non-source rows. Normal source actions elsewhere retain their existing contract.

`ForgeBranchDiffFile` limits the **root callers** to the selected file. It does not truncate downstream definitions at that file. Viewed marks, source folds, and Full/Semantic or line-context switches are not graph inputs. Moving a hunk between Viewed and Unviewed must neither duplicate nor reclassify a call. A successful `J` on a source row does change the index and must invalidate the affected graph.

## Reuse boundaries

The checkout already supplies several pieces, but not a complete historical call graph:

- [`DeclarationIndex`](../nvim/rust/forge/crates/forge-syntax/src/syntax/declaration_index.rs) records symbols, lexical scopes, references, import sources, aliases, and exports. Its declaration references explicitly exclude executable bodies. An import or type reference alone is not evidence of a call.
- [`DeclarationCalls`](../nvim/rust/forge/crates/forge-syntax/src/syntax/declaration_calls.rs) supplies callable ownership and signature positions. Despite its name, its callable records are not a list of resolved outgoing edges. Reuse ownership and parsed roots rather than parsing the same file again.
- [`PlanReferenceIndex`](../nvim/rust/forge/crates/forge-plan/src/references.rs) and [`DeclarationResolver`](../nvim/rust/forge/crates/forge-plan/src/declaration/mod.rs) demonstrate how to bind uses, relative modules, and named re-exports. Plan Review's [index builder](../nvim/rust/forge/crates/forge-plan-review/src/reference_index.rs) has a specific saved-plan contract. Do not manufacture a plan document for a Git comparison or make Git Status depend on plan storage. Extract only rules that can operate against a supplied source namespace. Keep plan-only rename identities, prose references, Algorithm/Change blocks, and presentation caches with Plan.
- The [shared diff analysis](../nvim/contributing/forge/architecture/diff-presentation.md) matches declarations on exact source pairs. Reuse its defensible identity matches and Git rename evidence. The [syntax cache](../nvim/contributing/forge/architecture/languages.md) already retains parsed roots. The [plan analysis cache](../nvim/rust/forge/crates/forge-plan/src/analysis.rs) is separately scoped. Reusing an extractor does **not** mean BranchDiff already shares Plan's resolver instance, or that a blob digest is enough to cache a resolved call.
- [`forge-git-status`](../nvim/rust/forge/crates/forge-git-status/src/service.rs) owns comparison admission and refresh. [`status_render.lua`](../nvim/lua/forge/status_render.lua) owns the section layout and semantic input capture. Use the same buffer, fold, gutter, revision, and window-restoration machinery. Do not build a parallel editor renderer or ask Lua to run Git or resolve TypeScript.

## Snapshot and graph contracts

The following are proposed responsibilities and type shapes, not existing APIs.

**Comparison read scope.** Bind the computation to a repository/worktree identity, resolved base tree, observed index version, and checkout identity. Preserve the document's optional path filter separately from the graph cache key. Expose side-specific reads for path lookup, blob identity/content, and module candidates. Resolve source files, barrel files, and any supported configuration files from the **same side**. An absent tracked path is not a failed read. A conflicted index entry is not stage zero. Never execute project code, download packages, consult unsaved buffers, or fill a missing historical file from disk.

An index stamp is a freshness check, not an immutable directory tree. Either capture a stage-zero path-to-object mapping for the admitted analysis or verify index identity across discovery and reads and discard a stale result. Retain the selected blob identities for later jumps. Do not write a tree or alter the index merely to open the section. A moved branch name must not quietly change an already published base. Refresh establishes a new generation.

**Per-file evidence.** Extract a callable's lexical identity, definition span, call expression span, call kind (direct invocation or construction), callee expression, and the binding evidence needed by resolution. Store exact byte ranges and the source identity internally. Convert to one-based lines for the gutter at presentation time. Distinguish functions, methods, nested named functions, and calls inside anonymous callbacks. Give callbacks stable lexical ownership where the two sides can be paired unambiguously. Source lines and sibling ordinals alone are insufficient to pair two anonymous callbacks after an insertion.

**Resolved endpoints.** A definition endpoint identifies side, repository path, blob, symbol, and definition span. A call occurrence also retains its caller-side site. Resolve lexical bindings before imports, respect shadowing, and resolve aliases and supported re-export chains through the side-specific reader. Resolve `this.method()` only with adequate receiver evidence. Distinguish static from instance members. Stop resolution on cycles. Preserve the difference between a known external symbol, an ambiguous receiver, unsupported syntax, and a source read error.

`this._proxy.closeQueryStream()` is a useful boundary case. The call site is real. A worker method with the same spelling is not proof of dispatch. Keep the authored callee name and an unavailable definition gutter unless an adapter proves the target. An unresolved row may expose its call site through a separately labeled action later. `Enter` must not pretend the caller's line is the callee's definition.

**Diff identity.** First pair callers and callees across sides. Within a matched caller, compare outgoing relationships by matched callee identity and call kind. Keep the ordered list of occurrences on each side. The same caller invoking the same callee three times creates one tree edge with three sites, not three unrelated children. If one site disappears but another remains, the relationship is unchanged. Changed argument values, return types, indentation, or line numbers alone do not produce edge changes. Rebinding the same spelling to a different definition produces one removed and one added relationship.

For an added caller, its outgoing relationships are added. For a removed caller, inspect only the base. For a matched callee reached through a newly added edge, compute its own outgoing diff: do **not** propagate the parent's green styling to children that already existed. Show ambiguous symbol matches as uncertain rather than guessing that similarly named functions were renamed. Do not pair unrelated unresolved calls across scopes by terminal method name alone.

**Projection identity.** Separate graph nodes from their appearances in the tree. A callee reachable through two callers shares analysis and definition data but needs two row identities, independent folds, and correct parent-relative styling. Derive a row identity from its root and edge path, not its visible row number. Preserve source order on each side and use deterministic merge order, with stable path and symbol tie-breakers. Detect recursion on the current ancestry, not using a global visited set. A recursive edge can be shown and navigated but not recursively expanded forever.

## Discovering roots without overstating coverage

Exclude test files from root discovery in both branch-wide and single-file reviews. Apply the same path rule to changed files, deleted files and unchanged importers before analyzing their bodies for roots. For TypeScript and TSX, recognize `*.test.ts`, `*.spec.ts`, their TSX equivalents and files under `test/`, `tests/` or `__tests__/` directories. Omit test roots entirely, with no toggle or separate group. Keep these files available for dependency resolution and ordinary source review.

Opening the section starts with callable candidates from eligible changed files, including deleted files. Expand into unchanged files as needed to resolve or display edges. Include callers whose import binding changes even if the body text does not. A pure signature change such as a return-type change on `_queryStream` is not a changed call flow if the resolved outgoing calls are unchanged.

A changed barrel can retarget callers in **unchanged importing files**. Walking outward from edited functions alone cannot find all of them. Maintain module dependency evidence as files are indexed. To claim complete roots for a supported repository scope, discover inbound importers of changed export surfaces on both snapshots, following re-exports transitively, and re-resolve candidate callers. Prefer a cheap module/import discovery pass to eager whole-repository body analysis. For a single-file review, examine that file's own dependency chain even if its body is unchanged and the source diff is empty. If a first release only covers changed files or partially indexed importers, explicitly label that coverage. Do not ship “No changed calls” for an incomplete scan.

Top-level roots are callers with changed outgoing edges, not every function in a modified file. Use unchanged ancestors only as optional context when there is evidence for them. Do not imply a known application entry point where none exists. Initially show distinct changed roots with expandable children. Avoid automatically unrolling the whole graph. Add repository-wide reverse “who calls this?” navigation later only if there is a separate need and a complete enough incoming-edge index.

## Cache ownership and invalidation

Split caches by what can change their answers:

1. **Extraction:** request the same `SourceAnalysis` root as Status file filters and diff expansion, keyed by grammar, byte digest and source representation. Each consumer can populate the cache for the others. Share in-flight parses and compute call occurrences only on Call Diff demand. Cache unresolved occurrences alongside the parse or in a derived-analysis cache keyed by content identity, language/grammar, and extraction rules. Keep repository paths outside reusable syntax facts unless they change language interpretation. Identical source bytes across base and index should not require two body walks.
2. **Resolution:** cache the binding result for a caller path and its extraction identity in a particular source namespace. Record dependencies on consulted modules, exports, supported resolver configuration, and negative lookups. A file appearing at a previously missing candidate path can invalidate a result just as much as editing a barrel. For the first release prefer invalidation on index-generation change over incorrect reuse. Keep immutable base results reusable. Narrow invalidation only after equivalence tests.
3. **Comparison and display:** reuse resolved edge sets across full and single-file documents when snapshot identities match. Cache graph comparisons independently of gutter width, filters, folds, and Viewed state. Carry per-document expansion intent separately. A file filter selects roots after analysis, not a new identity for every callee.

Use existing worker admission, cancellation, cache accounting, and paging. The initial collapsed section must cause **zero additional call-analysis jobs or dependency reads**. Coalesce identical pending requests. Opening a child performs only the work needed for that expansion. Keep partial results paged with continuation, not silently truncated. Do not introduce an arbitrary depth or file-count cutoff. Release document ownership on close and retain only evictable derived data. No SQLite table, storage migration, history version bump, or private review-mark file is needed for this feature.

## Host, transport, and editor integration

The Status service should own the Call Diff read model for a comparison, not the mutation journal. Use typed section and row targets that cannot be mistaken for file or hunk targets. Keep graph extraction and comparison free of Neovim types. The presenter produces ordinary document blocks, gutter chunks, fold metadata, and typed navigation handles. Lua displays them and captures input against the committed revision.

Trace an existing demand-loaded Status body through dispatch, reply, and publication before choosing the precise RPC shape. Prefer extending the existing read/demand family when its revision and lifetime semantics match. Otherwise introduce a named read operation with an explicit request and response for root demand, child demand, continuation, and definition lookup. Include document identity, comparison generation, target identity, and continuation identity where applicable. Keep method strings in the adapter and update the Rust types, Lua bindings, mocks, and recorded payloads together.

Model not requested, loading, ready, partial, unavailable, and failed distinctly. A supported complete scan with zero eligible roots gets a quiet empty row, including when only test callers changed. A parse failure in one file should not erase valid siblings. Present actionable failures at the section or affected root. Refresh and retry must not turn a failure into an empty success.

Changing the checkout, base, or index while an expansion is pending supersedes the request. Validate response identities before publishing any rows or following a jump. Keep the last usable tree visible while its replacement prepares, with its actions gated if stale. Preserve cursor, selection, and viewport for each window in the existing synchronous publication transaction. Collapsing while loading must not reopen the section when a reply arrives. Closing the document must not publish into a later buffer.

## Implementation sequence

Each milestone has an observable exit condition and can be reviewed independently.

1. **Establish source and input boundaries.** Trace `open_comparison`, snapshot refresh, body demand, `open_target`, Lua capture/selection, and native write admission. Specify the read-only target variant and side-specific source reader. Add a collapsed section behind development gating only after mutation rejection exists. Exit: opening a comparison performs no extra graph reads and pressing a write key on the heading cannot dispatch a write.
2. **Extract executable calls.** Build a TypeScript/TSX call-site extractor against existing syntax roots, including lexical owner, callbacks, constructors, and exact ranges. Keep references, assignments, property reads, imports, and comment examples out of the result. Exit: a small two-function example produces the expected sites without attributing a nested function's calls to its parent.
3. **Share the resolver seam.** Separate reusable relative-module, alias, and re-export resolution from Plan's workspace and proposal policy. Provide plan and Git-snapshot adapters. Keep the current Plan behavior and cache lifetime unchanged. Exit: resolve an imported constructor in a deleted base file and an aliased function in an index-only file, with conflicting worktree bytes deliberately ignored.
4. **Compare edges and find roots.** Implement same-side resolution, cross-side declaration pairing, grouping of repeated sites, and the coverage policy above. Add deterministic ordering, ambiguity reporting, and cycle handling. Exit: a return-type-only edit makes no root, a direct call replaced by an indirect path makes the right edge diff, and an unchanged caller with a retargeted import is not reported as unchanged.
5. **Add lazy section delivery.** Wire Rust service, router, typed Lua adapter, leased graph state, and recorded protocol fixtures. Support paging, cancellation, refresh, retries, and independent single-file root scope. Exit: two simultaneous expansions share analysis, stale results cannot publish, and a file-scoped root can expand into another file.
6. **Mount the presentation and navigation.** Insert the section above the two review sections, render left-aligned definition gutters and existing change highlights, and wire folding, exact-side source navigation, and jump-back. Gate actions both before editor dispatch and at the native target boundary. Exit: the Parquet-shaped example reads as one tree across files and both directions of mixed Visual selection are refused without side effects.
7. **Release and document.** Update [commands](../nvim/docs/forge/commands.md), [Status architecture](../nvim/contributing/forge/architecture/status.md), and the affected syntax/resolution architecture notes. Document supported languages and unresolved dispatch, not just the keys. Run affected Rust suites, editor integration cases, formatting and lint through configured checks, then the final `rust-build`. Verify in an isolated editor. Never drive or restart the user's live instance.

## Acceptance and regression coverage

Use synthetic multi-file repositories modeled on `pl-fileset`, not a dependency on that private checkout or a fixture copied from it. Test behavior at each owning boundary:

- **Cross-file reroute:** base caller calls `makeProvider`, which constructs a provider in another file. Index caller calls an imported class constructor and opens a dataset instead. Assert removed and added *edges*, correct definition paths and line numbers on both sides, and no fabricated relationship to a similarly named symbol.
- **Unchanged subtree:** a new call to an existing `reload` makes the incoming edge added. Expanding `reload` shows its already-existing helper calls as context. A pure move of the call down ten lines leaves its relationship unchanged but updates the navigation position.
- **Resolution:** cover aliases, local shadowing, namespace imports, a barrel retarget with unchanged importer bytes, a missing module later added, and an ambiguous proxy call. Assert that type-only imports and documentation examples do not create call edges. Conflicted, binary, or unsupported dependencies report unavailable evidence without discarding supported results.
- **Graph projection:** cover a new and deleted caller, duplicate sites, a shared callee under two roots, self-recursion and mutual recursion, deleted and renamed paths, branch-wide versus path-scoped roots, and repeated expansion. One side being unavailable must not classify every edge on the other side as added or removed.
- **Test callers:** change outgoing calls in several tests and one production function. Only the production function appears as a root. Verify the empty state for a test-only comparison and a single-file review of a test. Keep the test hunks visible in source review.
- **Cache and races:** exercise cold, warm, and invalidated reads. A fold or resize must not reparse. A changed barrel must re-resolve without reparsing identical caller bytes. Use a held mock reply to switch checkout, refresh, collapse, close, or move the cursor before delivery. Verify generation fencing, no stale jump, and no cursor restoration to an earlier position.
- **Shared parsing:** exercise Call Diff before and after a syntax-dependent file filter and source expansion. Verify one parse per resident source identity in either order, including simultaneous requests. A count-only request must leave the syntax cache cold.
- **Editor behavior:** use recorded host blocks and the mock client. Assert section order, collapsed startup, actual rendered function text without bracket labels, gutter alignment with duplicate basenames and narrow windows, shared addition/removal highlights, correct expansion and jump-back, and preservation of ordinary source folds. Confirm `S`, `U`, and `J` on every Call Diff row kind and across mixed Visual ranges send **no mutation RPC and no confirmation**. Verify that the same keys still work on an adjacent source hunk.

For a manual acceptance pass, open the Parquet branch comparison, leave Call Diff closed, then expand `getParquetLayerInfo`. Follow the removed factory to the base definition and the added constructor to the indexed definition. Repeat with the file-scoped command. Change only the working file and confirm neither tree nor definition jump switches to those bytes. Stage a relevant edit and refresh to confirm the tree changes. Removing the section registration should leave the existing source review, stored discussions, and review progress untouched.
