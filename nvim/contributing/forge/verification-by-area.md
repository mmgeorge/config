# Verification by area

Different evidence proves different things: source-only syntax analysis, a mock LSP response, and a real project server test are not interchangeable, so report them separately. This reference lists what to run for each area of Forge, and what each test proves. It assumes you have read [Building and testing](building-and-testing.md) and [Editor tests](editor-tests.md).

Run Rust filters as `cargo nextest run --cargo-profile dev --locked -p <package> <filter>` from `nvim/rust/forge`. To narrow the run to one target, add `--test <suite>` for an integration suite or `--lib` for library tests. Rebuild `forge` before running host fixtures. For a manual check, record the exact UI action and the result you observed.

On Windows, run `resolution::tests::` in `forge-shell` to check the names submitted for PowerShell discovery and the handling of missing names. For the native check, run `cargo run --profile dev --locked -p forge-shell --example powershell_resolution` from `nvim/rust/forge` outside Harness. It uses the installed interpreter to resolve the percent alias, a module-qualified command and Git, and checks that unquoted format placeholders fail. The automated tests use a fixed command catalog so interpreter startup time cannot change the result.

## Summary

| Area | Rust filters (`forge-harness` unless noted) | Editor fixtures |
| --- | --- | --- |
| Project checks | `checks::` | None |
| Plan review | `plan::` | `document::document`, `checks::plan_check_selection`, `workspace_definition::plan_workspace_definition` |
| Provider lifecycle | Exact selectors and package ownership below | `harness::prompt_lifecycle` |
| Input and queues | `runtime::queue::`, `input::`, `workflows::delivery::` in `forge-harness-service` | `harness::editor_prompt_captures_visual_text_and_active_session_before_input`, `harness::editor_prompts_create_an_active_timeline_and_show_its_live_status` |
| Foreground execution | `owners::stop::`, `cancellation::`, `tasks::` in `forge-harness-service` | `harness::prompt_lifecycle` |
| Status diff questions | None | `status::diff_question_uses_active_timeline_and_follows_change` |
| Status line staging | `--test selection partial_line` in `forge-diff` | `status::visual_stage_and_unstage_select_lines_within_a_hunk` |
| Status stashes | `stash::tests::` in `forge-git` | `status::stash_visual_selection_updates_the_selected_existing_entry`, `status::stash_unfold_and_pop_preserve_the_saved_index_split`, `status::stash_first_transfer_saves_a_new_native_entry`, `status::stash_restore_moves_only_the_selected_lines_back`, `status::stash_drop_confirms_and_removes_the_stash_under_the_cursor`, `status::stash_drop_confirms_and_removes_only_highlighted_stashes` |
| Transcript folds | None | `harness::message_folds` |
| Agent LSP tools | In `forge-tools`, run `every_semantic_tool_accepts_lua_selection` and `rename_tools_accept_lua_project_selection`. In `forge-harness`, run `tools::lsp::render::tests::workspace_listing_uses_paths_and_language_keys` | `workspace::lua_workspace_uses_configured_root_without_starting_server`, `root::marker_priority_matches_editor_configuration`, `semantic::mismatched_language_fails_before_document_requests`, `lsp::lua_project_selection_reaches_only_the_configured_server` |
| Background generation | `compaction` and `commit_message::` in `forge` | `harness::background`, `commit_settings` |
| Configuration controls | None | `picker::picker`, `settings::settings`, `commit_settings` |
| Provider registry | Run the registry and adapter selection tests with `cargo nextest run --cargo-profile dev --locked -p forge-providers --test catalog` | `client::provider_registry_config_reload` |
| Host session routing | In `forge-harness-service`, run `--test service` for routing, initialization, settings, queue admission, cancellation, history, tasks and plan review. Run `cancellation::conversation_undo_rewinds_native_history_and_keeps_provider_session` for the undo receipt, native rewind and subsequent prompt. The `harness_broker_stdio` suite in `forge` checks lease conflict responses. | `harness::prompt_lifecycle` |
| Harness tab labels | None | `harness::controller_native` |

## Input and foreground execution

Follow a pending message from `input/queue.rs` through the gates in `input/readiness.rs` to `broker/execution/admission.rs`. Run `runtime::queue::queue_edits_reject_stale_revisions_and_keep_other_reservations` for revision conflicts and `runtime::queue::failed_delivery_retry_resumes_the_original_prompt_before_queued_work` for delivery order.

Under `broker/execution/`, `foreground.rs` owns the request phase, `step.rs` applies observations in order, and `cancellation.rs` validates the selected target. Run `owners::stop::stop_discards_drafts_and_preserves_a_dispatched_opening_once` for retention after dispatch. Use `owners::stop::` for native interrupt handling and `cancellation::` for the client-visible result.

## Project checks

Run `cargo nextest run --cargo-profile dev --locked -p forge-checks -p forge-check-adapters -p forge-stream` for definitions, selection, adapter contracts, the Vitest reporter and output rollback. Include integration targets so the definition and reporter suites run.

Check resolution affects declared inputs, concrete commands, and the evidence the automatic gate accepts. The `checks::` tests cover durable tool receipts and revoked configuration callbacks. Check command execution has no Rust test, because `CheckSupervisor` launches every command as a real process; verify a change to command execution manually and record the command and result.

See [Extending project checks](extending-project-checks.md) when changing input binding or repository callbacks.

## Rust fixture setup

Use the `Client` in `forge-harness-service/tests/service/main.rs` for workflows
that begin with an editor request. It sends requests through `HarnessService`
with a scripted provider and reads the matching response from the output
channel. Use `request` to inspect a rejection and `call` to require a result.
Check receipt identity separately from the live queue snapshot, which can
advance during replay. To verify saved navigation, reopen the session through
a fresh service so the test reads persisted rows.

For an event sequence the standard mock cannot produce, install a scripted
provider with `forge_provider_fixtures::install` before opening the session.
Pass the fixture's temporary root and keep the registration guard alive
through shutdown. Use `register` when each launch needs a distinct provider,
as in a child session or a restart. The fixture catalog selects the nearest
registered root above the runtime directory. Other sessions use the usual
mock provider.

Use the public API of the crate that owns a lower-level invariant. Reserve
private tests for cases where a public call cannot expose the defect, such
as ordering between a journal write and publication to a second owner.
The [Harness test review](test-audit/README.md) records the coverage and
the reason for each exception.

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

Native mappings live in `forge-provider-codex`, `forge-provider-claude`, `forge-provider-copilot` and `forge-provider-antigravity`. Use `rg -n "fn <regression>" crates -g '**/forge-provider-*/src/**/*.rs'` to find a native fixture, then select that test in its package. Harness owns callback and executor tests. Real-host fixtures require a rebuilt executable and a fresh host with the current disposable-state version.

## Configuration controls

Run the picker and settings fixtures through the Lua runner after changing field layout, focus, or configuration actions, then inspect `/config` in a fresh host at wide and narrow terminal sizes.
