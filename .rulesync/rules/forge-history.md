---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/rust/forge/crates/forge-harness*/**/*'
  - 'nvim/rust/forge/crates/forge-session-view/**/*'
  - 'nvim/rust/forge/crates/forge-transcript/**/*'
  - 'nvim/rust/forge/crates/forge-exchange/**/*'
  - 'nvim/rust/forge/crates/forge-stream/**/*'
  - 'nvim/rust/forge/crates/forge-protocol/**/*'
  - 'nvim/rust/forge/src/**/*'
  - 'nvim/lua/forge/harness/**/*'
  - 'nvim/lua/forge/views/harness/**/*'
  - 'nvim/lua/forge/tests/integration/views/harness/**/*'
  - 'nvim/lua/forge/init.lua'
  - 'nvim/lua/forge/session.lua'
---
# Forge sessions and history

- **Stop reads as instant:** The UI never shows an interval for stopping. A cancelled turn reads as stopped from the acknowledgement, and a prompt or task resume sent after it reads as working at once, while the interrupt may still be outstanding. Never add a `Stopping`, `Cancelling`, or `Interrupting` label or status for a root turn. A slow interrupt surfaces only as the `stop_interrupt_slow` warning after five seconds and the `stop_interrupt_timeout` or `stop_interrupt_failed` error.
- **Startup and session opening must be instant:** Keep the first frame bounded by the visible exchange summary query and the small metadata and text reads needed to render it. Attach to an existing live owner when available. Defer execution initialization, provider work, and detail hydration until an action needs them. Opening a new session may persist its own required records. Opening saved history must neither replay events nor repair abandoned execution. An exchange without a committed result or a live owner displays as interrupted, and a recorded Stop displays as cancelled. Keep unfinished tools as recorded.
- **History cleanup is explicit:** Run physical history reclamation only through `:ForgePrune`. Session deletion records a tombstone. Startup, session opening, attach, and shutdown must never scan unrelated sessions, reclaim deleted rows or files, or collect unreferenced objects. Verify these boundaries with deterministic read and write assertions.
- **Live exchange performance.** Keep every normal streaming observation, turn settlement, Stop, and exchange close bounded by the work it owns. The active session and exchange supply live state. Issue zero application SQL reads on normal streaming and settlement paths, including reads embedded in writes. Persist only durable entity changes and content. Keep clocks in memory. Reserve reads for owner attach, detached settlement, explicit saved history, and addressed updates to evicted records.
- **Saved timeline hydration:** Use owning rows and bounded content reads when reopening saved history, rendering its preview, expanding a saved fold, or resolving a historical row target. Keep event replay out of each path and cover the read boundary in the hydration regression. Persist new display facts with their owning records. Fix missing display facts at the writer.

## Persisted history

- **Track migration debt.** When compatibility requires a compromise, such as leaving a column nullable even though every new row requires a value, update `nvim/contributing/forge/migration-debt.md` in the same change. Record the intended invariant, why existing data prevents it, how readers handle older rows, and what to tighten or remove at the next approved breaking format change. Review the list at that change and remove resolved entries.

`storage::state::VERSION` selects `state/vN/`. The history SQLite database's `user_version` identifies the schema revision within that directory. Apply the repository's approval rules for table changes and state directory version bumps separately.

- **Support upgrades, not downgrades.** Run each database with the Forge build that supports its format. The new build should keep existing history readable, but an older build does not need to read records written by the new build. If the schema and existing rows need no changes, and the new build can read them with their original meaning, do not migrate or hide history just because the older build cannot read a newly written value. Do not reopen an upgraded database with an old build.
- **Migrate in place** only to add a nullable column that needs no backfill, make an existing column nullable, or relax or remove an existing SQL `CHECK` constraint. Preserve existing data and IDs. Advance the history schema revision without changing the state directory version. Recognize older schemas only as explicit migration inputs, not as runtime formats.
- **Require an approved state directory version bump** when adding a SQL `CHECK` constraint or making one more restrictive, because it can reject rows that the previous schema accepted. Propose a fresh state directory when the new build cannot read or safely recover existing records and an in-place migration is not supported. A new persisted enum discriminant that older builds cannot decode still requires a compatibility boundary. Adding the variant only in code, making a performance-only index change, or retiring a display marker does not require a state directory version bump.
- **Use a fresh directory for an approved bump.** Finalize the schema and directory version together. Remove runtime readers, writers, and fallbacks for superseded directories. Do not migrate between directories. The new host hides older sessions and plans from listing, preview, inspection, fork, and resume. If an intermediate build wrote an incompatible format under the approved version, ask before choosing another version.
- **Validate at open.** The Rust host validates the history database's identity, revision, and required schema before admitting prompts, restoring sessions, or starting owners or recovery. Reject unsupported revisions and structural mismatches. Read-only opens validate but never migrate. Older builds must refuse newer revisions without changing them.
- **Upgrade only on writable startup.** Acquire exclusive access through the state lease and recheck the input under that lease. If another host still uses the store, report the conflict and leave it untouched. Apply the migration in a transaction, validate the resulting schema and foreign keys, and publish the new revision in the same commit before opening the normal owner path.
- **Preserve history on failure.** Roll back a failed migration, stop startup, and report the underlying cause in logs and the UI. Do not accept execution requests or clear history automatically. Keep settings, configuration, and permissions outside `state/`. Hosts hold leases outside the directories they protect so `ForgeHistoryClear` can skip and report live versions without interpreting their contents.
- **Verify and hand off.** Use disposable fixtures, never the user's database. Cover fresh and current stores, unsupported revisions, a matching revision with an invalid schema, and read-only validation. For migrations, also cover preservation, rollback, older-build rejection, and no writes when exclusive access is unavailable. For a state directory bump, verify that fresh state works alongside a live old version, stale versions can be removed, and settings survive. Never restart the user's editor. The rebuilt host applies a supported migration after the user restarts Neovim.
