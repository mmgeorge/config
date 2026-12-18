# Verification by area

Choose the suite that owns the behavior. Rust covers host state, analysis and persistence. Lua covers what a person sees and can do in Neovim. A scripted provider exercises the integration without connecting to a live service.

## Summary

Run Rust examples from `nvim/rust/forge` and Lua examples from the repository root. See [Building and testing](building-and-testing.md) for setup and [Editor tests](editor-tests.md#run-a-fixture) for selectors.

```nu
cargo nextest run --cargo-profile dev --locked -p forge-git-status --test status
nu .forge/checks/lua-tests.nu --suite status --list
```

The table lists starting points. The editor column gives suite names or a specific fixture.

| Behavior | Rust packages and targets | Editor coverage |
| --- | --- | --- |
| Diff alignment and display | `forge-diff`, `forge-diff-view`, `forge-source-view` | `buffer`, `status` |
| Staging, discussions and refresh | `forge-git-status`, `forge` filter `status_snapshot` | `status` |
| Worktrees and stashes | `forge-git`, `forge-git-status` | `status` worktree cases |
| Plans and annotations | `forge-plan`, `forge-plan-review` | `plan_review` |
| Session routing, reports, Stop and queues | `forge-harness-service` target `service`, `forge` target `harness_broker_stdio` | `harness`, `client` |
| Provider selection and dispatch | `forge-providers` target `catalog`, adapter packages | `provider_smoke` |
| Language server requests | `forge-tools`, `forge-harness` | `lsp` |
| Commit drafts | `forge` filter `commit_message::` | `status` |
| Text correction | `forge-spelling` target `correction` | [Text fixtures](text-verification.md#fixtures) |
| Configuration | `forge-harness-service` | `picker`, `harness` |

On Windows, `forge-shell` tests use a fixed command catalog. To check PowerShell discovery against the installed interpreter, run `cargo run --profile dev --locked -p forge-shell --example powershell_resolution`.

## Source comparison fixtures

Each [unit case](diff-units.md) has two files under `forge-diff/tests/fixtures/<language>/<behavior>/`, named `case.before.<ext>` and `case.after.<ext>`. The [language suite](../../rust/forge/crates/forge-diff/tests/languages/main.rs) discovers pairs and applies edits in both directions. Each language module can also check matching, ambiguity and source spans.

```nu
cargo nextest run --cargo-profile dev --locked -p forge-diff --test languages typescript::source_pairs_round_trip
cargo nextest run --cargo-profile dev --locked -p forge-diff -p forge-diff-view
```

Round trips prove byte preservation. To check identity, follow each changed declaration and its uses between the files. A correct patch can still show a moved method as an unrelated deletion and addition. Reviewed display cases use `expected.diff` for source correspondence and `expected.rows` for presentation. The comparison suite checks normal and one-row pages. Staging has separate coverage in `forge-git-status`.

For a visual check, open `:ForgeDiffBeforeAfter` from the fixture directory and expand the heading. Compare both gutters and the underlying revised text with the sources. Check that combined rows strike only removed fragments, leaving unchanged punctuation and complete graphemes intact. Split a replacement with Tab and recombine it from either side. A final newline change should leave the last token intact. An optional baseline revision compares tracked changes instead of pairs.

## Input and foreground execution

The `service` target in `forge-harness-service` separates queue revisions (`runtime::queue::`), native interruption (`owners::stop::`) and the client-visible result (`cancellation::`). Two useful regressions cover conflicting edits and an opening prompt that has already reached the provider.

```nu
cargo nextest run --cargo-profile dev --locked -p forge-harness-service --test service queue_edits_reject_stale_revisions_and_keep_other_reservations
cargo nextest run --cargo-profile dev --locked -p forge-harness-service --test service stop_discards_drafts_and_preserves_a_dispatched_opening_once
```

## Project checks

The [project check suites](architecture/project-checks.md) cover input selection, adapters, reporter output and rollback. Harness tests cover tool receipts and callback permissions. A scripted completion exercises the supervisor lifecycle without running a repository command.

```nu
cargo nextest run --cargo-profile dev --locked -p forge-checks -p forge-check-adapters -p forge-stream
cargo nextest run --cargo-profile dev --locked -p forge-harness checks::
```

## Rust fixture setup

[Host test setup](building-and-testing.md#test-design) covers scripted providers and service requests. Reopen a session through a fresh service to verify persisted state independently of the live owner.

For Git fixtures, `forge_test_support::git_repository()` copies the repository prepared by the [Nextest setup script](../../rust/forge/.config/fixture_root.nu). Keep session data outside the copied worktree. On Windows, open stores can prevent directory removal. Declare the temporary directory field after the handles it owns so Rust drops those handles first.

## Provider lifecycle

The catalog tests compare the selectable providers with the scripted fixtures. Adapter tests exercise native frames. The runtime covers cleanup and completion, and the service covers admission and cancellation. The [editor smoke suite](editor-tests.md#run-a-provider-smoke-test) checks the complete prompt-to-transcript path.

```nu
cargo nextest run --cargo-profile dev --locked -p forge-providers --test catalog
cargo nextest run --cargo-profile dev --locked -p forge-provider-runtime --test runtime cleanup_failure_retains_native_result_and_fences_without_completion
cargo nextest run --cargo-profile dev --locked -p forge-harness-service --test service isolated_generation_rejects_missing_models_and_cancels_in_flight
```

## Configuration controls

The picker and Harness suites cover field layout, focus and actions. Check `/config` at wide and narrow widths for clipping and focus changes.
