# Authoring `docs/walkthrough.json`

`docs/walkthrough.json` is an ordered JSON array of inline review comments rendered above declarations in `PlanReview`. Reviewers step through entries `1..N` in order. `PlanReview` sorts files by their earliest comment index.

## Schema

- `path` (required): changed repository-relative path (destination for renames, original for deletions).
- `symbol` (required): qualified declaration name such as `Worker::start` (an unambiguous short name also works, and deleted files use baseline declarations).
- `title` (required): 3 to 7 plain-text words naming the action and domain subject.
- `comment` (required): nonblank Markdown rendered above the symbol.

## Selection and Order

Order entries along the runtime path from entry point through setup, execution, and failure boundaries. In a multi-concern file, place one comment per distinct decision on its owning symbol (revisiting that file later is fine when following a caller-to-callee handoff).

- **Open at the top-level entry point,** such as registration, route, command, or public constructor.
- **Cover key runtime steps:** Include each major step through setup, initialization, and execution.
- **Call out limits and exceptions:** Include non-obvious constraints, capability limits, protocol quirks, fail-closed checks, etc.
- **Skip noise:** Omit mid-stack pass-through wrappers whose target helper already has a comment, mechanical parameter or error-attribution plumbing, module declarations, and tests.

## Style

Anchor each entry strictly to what the diff at that symbol changes, never unchanged surrounding code or another function's work.

- **Imperative title, declarative comment:** Name the action in `title`, then describe how the change works in 1 to 2 succinct present-tense sentences without restating the title.
- **Add reasons only when non-obvious:** State the change on its own when self-explanatory, and include the reason only when a reviewer could not infer it from the diff.
- **Plain English:** Name real domain objects (such as bearer tokens, search indexes, or cache lookups) and explain what checks or flags allow or block rather than repeating internal enum names, shorthand, or unnecessary symbol names.
- **Scannable Markdown:** Use a short lead-in with bullets for multiple endpoints, rules, or branches, and **bold** or *italics* sparingly for key emphasis.

## Examples

### Registration and capability limits (Scoped API tokens)

```json
[
  {
    "path": "src/http/routes.rs",
    "symbol": "register_account_routes",
    "title": "Register token management API routes",
    "comment": "Exposes three account endpoints under `/api/tokens`:\n- `POST`: issue a new token (returns plaintext once)\n- `GET`: list prefixes, scopes, and expiry\n- `DELETE /{id}`: revoke immediately"
  },
  {
    "path": "src/auth/token_store.rs",
    "symbol": "TokenStore::create",
    "title": "Create scoped API tokens with hashed secret storage",
    "comment": "Tokens are created with a visible prefix (`app_live_` plus 8 random characters) and 32 random secret bytes. The short prefix makes it easier to identify tokens in logs."
  },
  {
    "path": "src/auth/token_service.rs",
    "symbol": "TokenService::issue",
    "title": "Enforce explicit token scope limits",
    "comment": "New tokens declare a narrow set of permissions:\n- Requires a nonempty scope allowlist\n- Rejects inherited full-account access\n- Caps effective permissions at the user's current role"
  },
  {
    "path": "src/auth/middleware.rs",
    "symbol": "AuthMiddleware::authenticate",
    "title": "Verify bearer token and scopes",
    "comment": "Incoming bearer tokens are checked before route handlers run:\n- **Invalid tokens:** Revoked or expired hashes return `401`\n- **Scope checks:** Token scopes are intersected with the user's role so guards return `403` on missing scopes"
  },
  {
    "path": "src/auth/token_store.rs",
    "symbol": "TokenStore::touch_last_used",
    "title": "Throttle last-used timestamp writes",
    "comment": "Updates are capped at **once per hour** per token, avoiding write contention on the tokens table during bursty CI runs."
  }
]
```

### Multi-concern module and private hooks (Search plugin and index cutover)

```json
[
  {
    "path": "crates/search/src/plugin.rs",
    "symbol": "SearchPlugin::register",
    "title": "Register search plugin",
    "comment": "Document indexing, query routing, and admin reindex commands are wired through the new plugin."
  },
  {
    "path": "crates/storage/src/ledger.rs",
    "symbol": "WriteLedger::after_commit",
    "title": "Expose post-commit change hook",
    "comment": "External plugins can now subscribe to *committed* record changes instead of raw writes. The search plugin uses this hook so rolled-back transactions never enter the index."
  },
  {
    "path": "crates/search/src/rebuilder.rs",
    "symbol": "IndexCutover::commit",
    "title": "Validate staging index before cutover",
    "comment": "The live read alias stays untouched until the full staging index passes:\n- Field and analyzer mappings must match the configured index schema\n- Smoke queries run against the **read-only** staging shard, which is discarded on any error"
  },
  {
    "path": "crates/search/src/worker.rs",
    "symbol": "IndexWorker::apply_batch",
    "title": "Guard against stale index updates",
    "comment": "Before writing a document batch, each record's write sequence is compared against the indexed entry. Retried queue deliveries can arrive out of order and would otherwise overwrite newer edits."
  },
  {
    "path": "crates/search/src/recovery.rs",
    "symbol": "RecoveryStore::load_replay_marker",
    "title": "Consume replay marker file once",
    "comment": "Startup replay markers are handled differently from periodic checkpoints:\n- **Replay marker (`replay.lock`):** Removed on boot *even when replay fails* to prevent restart loops\n- **Checkpoints:** Kept on disk after loading"
  },
  {
    "path": "crates/search/src/codec.rs",
    "symbol": "IndexedDocumentCodec",
    "title": "Decode typed search document payloads",
    "comment": "Stored search documents decode through a dedicated codec because generic deserialization cannot round-trip typed document IDs without breaking existing index segments on disk."
  }
]
```

### Small focused optimization (Coalesce concurrent cache misses)

```json
[
  {
    "path": "src/cache/metadata.rs",
    "symbol": "MetadataCache::get",
    "title": "Keep metadata cache hits lock-light",
    "comment": "Lookups check the cache under a read lock first and enter the sharded in-flight map *only* on a miss. Concurrent hits stay on the read-only fast path without waiting on upstream requests."
  },
  {
    "path": "src/cache/flight.rs",
    "symbol": "FlightTable::join_or_spawn",
    "title": "Share one upstream fetch per key",
    "comment": "Missing keys share one detached broadcast fetch, and its in-flight entry is removed **before** broadcasting the result. Clearing the entry first lets callers arriving after a transient failure start a fresh fetch instead of seeing the stale error."
  },
  {
    "path": "src/cache/flight.rs",
    "symbol": "FlightGuard::drop",
    "title": "Cancel fetch after last waiter drops",
    "comment": "The shared fetch task runs detached from the first caller's future and cancels *only* when the final waiter drops. An early timeout on the first caller lets remaining followers finish without restarting the upstream request."
  }
]
```
