# Verification by area

Different evidence proves different things: source-only syntax analysis, a mock LSP response, and a real project server test are not interchangeable, so report them separately. This reference lists what to run for each area of Forge, and what each test proves. It assumes you have read [Building and testing](building-and-testing.md) and [Editor tests](editor-tests.md).

Run Rust filters as `cargo nextest run --cargo-profile dev --locked -p <package> <filter>` from `nvim/rust/forge`. To narrow the run to one target, add `--test <suite>` for an integration suite or `--lib` for library tests. Rebuild `forge` before the [provider smoke suite](editor-tests.md#run-a-provider-smoke-test). For a manual check, record the exact UI action and the result you observed.

On Windows, run `resolution::tests::` in `forge-shell` to check the names submitted for PowerShell discovery and the handling of missing names. For the native check, run `cargo run --profile dev --locked -p forge-shell --example powershell_resolution` from `nvim/rust/forge` outside Harness. It uses the installed interpreter to resolve the percent alias, a module-qualified command and Git, and checks that unquoted format placeholders fail. The automated tests use a fixed command catalog so interpreter startup time cannot change the result.

## Source comparison fixtures

Use the [unit checklist and authoring instructions](diff-units.md) to assign
single-document cases and distinguish exact edit coverage from semantic evidence.

For manual review, run `:ForgeDiffBeforeAfter` from the fixture directory and
expand the pair headings. Inspect both the rendered terminal cells and the
underlying revised text. Only removed fragments of combined rows should carry
strikethrough. Check the boundaries around Unicode combining sequences and
unchanged punctuation. Split a replacement with Tab and recombine it from
either side. Check that a final newline change leaves the last token intact.
For automated coverage, follow `forge-diff-view/tests/comparison/inline.rs`
for exact gutter positions and highlights and `forge-source-view/tests/saved.rs`
for the command's initial display and controls.

To review saved tracked integration changes, pass the
fixture's baseline revision. The `forge-source-view` integration suite covers
recursive pair discovery and opening a second comparison independently.

Place each pair in `forge-diff/tests/fixtures/<language>/<behavior>/`. Use a short behavior name such as `shadowed_rename`. A focused directory needs just `case.before.<ext>` and `case.after.<ext>`. Keep complete declarations, relevant neighbors and the original line endings.

Use `forge_diff::test_support::fixture("text/changed_value")` to load a named pair at runtime or `fixtures("typescript")` to visit the whole language in stable order. Consumers outside the diff crate enable its `test-fixtures` feature as a development dependency. Resolve optional expectation files through `fixture_path` so the tests share one root. Avoid embedding fixture contents or hardcoding paths between crates.

The `languages!` list in `forge-diff/tests/languages/main.rs` registers each folder once with its expected parser or `None` for plain text. An optional Rust file holds behavior-specific assertions. Each language test discovers all pairs and verifies exact forward and reverse edits. Filter `rust-test` by `typescript::source_pairs_round_trip` for one language or `source_pairs_round_trip` for all. Run the package to check registration as well. Round trips alone cannot establish that a move or rename was correct.

For reviewed presentation cases, supply independently authored `expected.diff` correspondence and `expected.rows` presentation. The shared `cases.json` maps the imported examples to their original path and Git ranges. Review both original files when updating expectations. Run the comparison suites in `forge-diff` and `forge-diff-view` and check staging separately in `forge-git-status`. The view suite checks one-row and normal pages.

## Summary

| Area | Rust filters (`forge-harness` unless noted) | Editor fixtures |
| --- | --- | --- |
| Project checks | `checks::` | None |
| Plan review | `plan::` | `--suite plan_review` covers review navigation, comments, and decisions |
| Provider lifecycle | Exact selectors and package ownership below | `provider_smoke` |
| Input and queues | `runtime::queue::`, `input::`, `workflows::delivery::` in `forge-harness-service` | `harness::composer_submit_and_stop_keep_keypress_order`, `harness::stop_restores_drafts_and_attachments_before_newer_typing` |
| Forge report review | `report_create_waits_for_exact_review_and_preserves_existing_reports` in `forge-harness-service` | `harness::report_command_submits_type_specific_instructions_and_keeps_the_authored_draft`, `harness::report_reviews_render_and_send_only_their_own_decision` |
| Foreground execution | `owners::stop::`, `cancellation::`, `tasks::` in `forge-harness-service` | `harness::work_after_stop_reuses_the_status_split_without_moving_focus` |
| Status discussion anchors | `status_snapshot` covers capture, staging, unstaging, deletion and reversion. In `forge-diff`, `line_mapping` covers moves and deletions and `discussion_ranges_follow_survivors` combines edits around and inside selections with LF and CRLF. | `status` covers shared and independent ranges, old and new sides, filtered staged copies, file and hunk folds during streaming, partial pages, retries and stale replies across file and HEAD changes. |
| Status diff discussions | `status_request_follows_only_its_exchange_in_the_active_session` in `forge-harness-service` | `status` covers composer placement and captions, deferred reads, queued changes, live answers and handoffs |
| Status stage and unstage | `displayed_group_selects_the_same_edits_from_each_row` and `visual_selection_leaves_other_group_members_in_place` in `forge-git-status` | `status` covers line, group, file, split and delayed update positioning |
| Status worktrees | `worktree::` in `forge-git-status` covers linked checkouts, revisions, stale refs, registration conflicts, creation, copy scope, timestamps, partial failures and removal consent | `worktree` covers opt-in copying, retries and setup order. `worktree_terminal` covers workspace matching, layouts, pane selection and duplicate prevention. Status integration covers search, pins, archives, PR updates and deletion. |
| Omitted diff context | Run the `gap` filter and `expanding_context_preserves_displayed_hunk_stage_and_unstage` in `forge-git-status` | `buffer`, `status` and `harness` cover window focus, selection, copying, repeated presses and stale responses |
| Status refresh and inline cards | `changed_file_refresh_retires_old_body_before_reloading` in `forge-git-status` | `status` covers source deletion, screen offsets, shared attachments and returning to hidden views |
| Status stashes | `stash::tests::` in `forge-git` | None |
| Agent LSP tools | In `forge-tools`, run `every_semantic_tool_accepts_lua_selection` and `rename_tools_accept_lua_project_selection`. In `forge-harness`, run `tools::lsp::render::tests::workspace_listing_uses_paths_and_language_keys` | `--suite lsp` covers project selection, diagnostic refresh, and buffer attachment after rename |
| Background generation | `compaction` and `commit_message::` in `forge` | `status::manual_commit_draft_survives_a_shared_about_response` |
| Configuration controls | None | `picker`, `harness::winbar_reflects_access_and_approval_policy` |
| Provider registry | Run the registry and adapter selection tests with `cargo nextest run --cargo-profile dev --locked -p forge-providers --test catalog` | `provider_smoke` |
| Host session routing | In `forge-harness-service`, run `--test service` for routing, initialization, settings, queue admission, cancellation, history, tasks and plan review. Run `cancellation::conversation_undo_rewinds_native_history_and_keeps_provider_session` for the undo receipt, native rewind and subsequent prompt. The `harness_broker_stdio` suite in `forge` checks lease conflict responses. | None |
| Harness tab labels | None | `harness::session_name_stays_in_tab_and_sandbox_status_in_winbar` |

## Input and foreground execution

Follow a pending message from `input/queue.rs` through the gates in `input/readiness.rs` to `broker/execution/admission.rs`. Run `runtime::queue::queue_edits_reject_stale_revisions_and_keep_other_reservations` for revision conflicts and `runtime::queue::failed_delivery_retry_resumes_the_original_prompt_before_queued_work` for delivery order.

Under `broker/execution/`, `foreground.rs` owns the request phase, `step.rs` applies observations in order, and `cancellation.rs` validates the selected target. Run `owners::stop::stop_discards_drafts_and_preserves_a_dispatched_opening_once` for retention after dispatch. Use `owners::stop::` for native interrupt handling and `cancellation::` for the client-visible result.

## Project checks

Run `cargo nextest run --cargo-profile dev --locked -p forge-checks -p forge-check-adapters -p forge-stream` for definitions, selection, adapter contracts, the Vitest reporter and output rollback. Include integration targets so the definition and reporter suites run.

Check resolution affects declared inputs, concrete commands, and the evidence the automatic gate accepts. The `checks::` tests cover durable tool receipts and revoked configuration callbacks. Check command execution has no Rust test, because `CheckSupervisor` launches every command as a real process; verify a change to command execution manually and record the command and result.

See [Extending project checks](extending-project-checks.md) when changing input binding or repository callbacks.

## Rust fixture setup

Use `forge_test::client::Client` for workflows
that begin with an editor request. It sends requests through `HarnessService`
with a scripted provider and reads the matching response from the output
channel. Use `request` to inspect a rejection and `call` to require a result.
Check receipt identity separately from the live queue snapshot, which can
advance during replay. To verify saved navigation, reopen the session through
a fresh service so the test reads persisted rows.

For custom events, configure a fresh `MockProvider` with `session`, `child` or
`generation` before the corresponding launch. Pass it to
`Test::new().provider(provider).await?`. Each host owns its routes. Use
`sessions` for a different peer on each launch. Drop the receiver returned by
`hold_children` once all intended children arrive so later launches run normally.

Use the public API of the crate that owns a lower-level invariant. Reserve
private tests for cases where a public call cannot expose the defect, such
as ordering between a journal write and publication to a second owner.
Explain the private invariant beside the test and why a public workflow cannot observe it.

Use a plain temporary directory for ordinary broker and service workflows. For tests that need a committed worktree, use `forge_test_support::git_repository()`. The nextest `fixture-root` setup script ([`.config/fixture_root.nu`](../../rust/forge/.config/fixture_root.nu)) prepares one repository per run. Each test copies it without launching Git. Keep the session data root outside the copied worktree.

The same script gives every nextest run its own temporary-directory root, `<OS temp>/forge-tests/<first eight characters of the run ID>/`, and exports it as `TMP`, `TEMP` and `TMPDIR`, so every `tempfile` fixture and `std::env::temp_dir()` path in a test lands there. `tempfile::TempDir` ignores deletion errors, and Windows refuses to delete a file that is still open, so a fixture dropped before its SQLite stores and lock files close leaves a remnant. The per-run root keeps those remnants out of the shared temporary directory, and the next run removes run directories unmodified for a day. The root stays short because checkpoint recovery files nest two 64-character digests and Windows still limits many paths to 260 characters. Declare a fixture's `TempDir` after every store, controller, or provider that holds files inside it, because Rust drops fields in declaration order.

`nvim/rust/forge/clippy.toml` makes `rust-lint` reject three calls: a direct `rusqlite::Connection` open, `SqliteStore::open` or `SqliteStore::read_only`, and `std::thread::sleep`. History goes through `HistoryWriter` and `HistoryReader`, and a thread that must wait uses a channel, a condition variable, or the Tokio clock. A production call that cannot comply carries `#[expect(clippy::disallowed_methods, reason = "..")]` stating why; test modules, examples, and stdio fixtures are exempt because they build storage through handles of their own. Internal storage fixtures open a second connection through `storage::test::raw_connection`. Integration tests that need to seed a malformed record use the public database path and a scoped connection to the fixture store.

## Provider lifecycle

Compile the affected package first, with a 300-second compile deadline. Select the exact regression for the changed boundary; source files and broad module filters are not substitutes for a named regression. These selectors name current test functions and describe their coverage, not recorded passing results.

- `forge-provider-codex`: `provider::continuation_tests::initialization_accepts_newer_versions_and_reports_invalid_versions` checks minimum-only version validation, newer CLI support, and repeated connection cleanup.
- `forge-provider-codex`: `provider::continuation_tests::cancellation_before_start_acknowledgment_interrupts_after_admission` checks that temporary Background input reaches native dispatch with read-only access and denied approvals, then cancels the exact invocation.
- `forge-harness`: `provider::text_generation::isolated::tests::dropped_waiter_and_validator_rejection_collect_temporary_sessions` checks retained cleanup and final-answer selection when native activity accompanies the response.
- In `forge-harness-service`, `runtime::native::isolated_generation_rejects_missing_models_and_cancels_in_flight` checks validation and cancellation at the native boundary.
- In `forge-harness-service`, `runtime::native::isolated_generation_submits_only_on_demand_and_returns_before_collection` checks model selection, prompt admission and result delivery during collection.

- `forge-provider-runtime`: `turn_runner::cleanup_failure_retains_native_result_and_fences_without_completion` checks unavailable publication after failed collection without ordinary completion.
- `forge-provider-api`: `turn::only_normal_completion_permits_automatic_continuation` checks normal completion versus token limit, request limit, refusal, failure, and interruption.

- In `forge-harness-service`, `coordination::recovery::rejected_child_messages_keep_their_assignment_across_resume` verifies that replay stays bound to its original assignment after restart.
- `forge-harness` runs `broker::test::agent::child_report_stays_pending_during_restart_finalization` to check when a child report reaches the parent.

For example, from `nvim/rust/forge`:

```nu
cargo check --profile dev --locked -p forge-provider-runtime --lib
cargo nextest run --cargo-profile dev --locked -p forge-provider-runtime --test runtime -E 'test(=turn_runner::cleanup_failure_retains_native_result_and_fences_without_completion)'
```

Run `cargo nextest run --cargo-profile dev --locked --workspace harness_fixtures_keep_the_host_catalog_and_use_scripted_owners` after changing an adapter declaration or the catalog order. The test compares the host and fixture declarations and verifies scripted construction. The adjacent `selection_and_creation_share_declared_support` test exercises the native factories.

Native mappings live in `forge-provider-codex`, `forge-provider-claude`, `forge-provider-copilot` and `forge-provider-antigravity`. Use `rg -n "fn <regression>" crates -g '**/forge-provider-*/src/**/*.rs'` to find a native fixture, then select that test in its package. Harness owns callback and executor tests. Each editor smoke case uses a current executable and a fresh temporary data directory.

## Configuration controls

Run the picker and Harness configuration cases through the Lua runner after changing field layout, focus, or configuration actions. Then inspect `/config` in a fresh host at wide and narrow terminal sizes.
