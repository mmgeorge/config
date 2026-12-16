# Editor tests

Use Lua tests for behavior the editor owns. For example, Rust tests verify which messages survive Stop. A Lua test verifies that Stop preserves newer text in the composer and shows the cancelled prompt in the transcript. Client tests also cover how Lua handles callbacks and publication replay.

Start at the editor state the interaction needs. Use a mocked client or a recorded host payload to control the order of replies and events. Drive the real editor operation and assert its visible effect. Cover host behavior in the owning Rust suite.

Within the Lua suite, only the provider smoke cases launch Forge. Each selectable provider has one case that exercises the path through Neovim, the built host and a scripted offline peer.

## Test layout

Forge keeps its Lua integration suite under `nvim/lua/forge/tests/integration/`. Each top-level case runs in its own Neovim. Choose the area that owns the editor behavior. For example, add Status cases to `views/status/status.test.lua` and client cases to `client/client.test.lua`, relative to that directory.

Every test file ends in `.test.lua` and returns a [mini.test](https://github.com/nvim-mini/mini.test) set. Declare each case at column zero as `T["name"] = function() ... end` for discovery. Load test helpers by repository path at file scope, before changing directory. Keep shared helpers in `tests/support/`, fixture data and manual scripts in `tests/fixtures/`, and notes in `tests/plans/`.

### Isolation

Start each case with the editor state needed for one interaction. Require plugin modules inside cases or hooks. Use `MiniTest.expect.equality` for comparisons and `MiniTest.expect.error` for failures. Where a set uses `support/isolation.lua`, reset work owned by the test through its `post_case` hook before the helper restores editor and module state.

Register cleanup from the case body with `MiniTest.finally`. Wrap fallible cleanup in `pcall` because mini.test runs those callbacks without protection. A callback runs when the function that registered it returns, so a callback registered in a setup hook would run before the case starts.

### Editor interaction

The runner starts each Forge case in a fresh headless Neovim. Do not launch another editor from a test. Feed keys with `support/keymap.lua`, set `vim.o.columns` and `vim.o.lines` for layout cases, and redraw before inspecting screen positions or cells. Keep window and buffer handles local to the fixture.

### Shared helpers

`tests/support/` holds the code that cases would otherwise repeat. Each helper below takes effect for the rest of the current case and undoes itself through `MiniTest.finally`, except `wait.lua`, `buffer.lua`, and `keymap.lua`, which change nothing that outlives the call.

| Helper | Use |
| --- | --- |
| `isolation.lua` | Use `isolation.drain_scheduled_work()` before checking that a queued callback had no effect. It runs pending `vim.schedule` callbacks and the work they schedule. For a positive outcome wait for the specific condition. Drive timers with a mock clock. |
| `wait.lua` | `wait_until(condition, message, { timeout_ms, errors, context })` polls every 5 ms for at most 1000 ms by default and fails with `message`. It fails fast when the `errors` list is non-empty and appends `context()` to the failure. Keep `timeout_ms` at or below 4000, because each case is killed at five seconds. |
| `buffer.lua` | It reads and writes whole buffers through `lines`, `text`, and `set`, reads one-based rows through `line`, creates `scratch` buffers, and finds the row containing some text through `find_row`. Files with a local `buffer` variable load it as `buffer_support`. |
| `keymap.lua` | `invoke` runs a mapping's Lua callback in the current window, resolving a buffer-local mapping in `buffer`. `get` asserts that a mapping exists, `find` returns nil when it does not, and `feed` types keys through `vim.keycode`. |
| `temp.lua` | `directory(label)` and `file(label, lines)` create temporary paths that are deleted when the case ends. |
| `stub.lua` | `stub(target, key, value)` replaces one field and returns the original. |
| `notify.lua` | `capture({ min_level, notifications })` records `vim.notify` messages and, optionally, `forge.infra.notifications` reports, and offers `messages()`, `clear()`, and `assert_none()`. |
| `mock_client.lua` | `new()` installs a scripted host for one case. Register bound RPC operations and control delivery with request handles. `recording(name)` reads a fresh protocol payload. See [Control reply timing](#control-reply-timing). |
| `harness_controller.lua` | `open()` wires the Harness controller to the scripted client. Use `attach()` and `activate()` separately when the case needs state before opening. |
| `harper_server.lua` | `install()` replaces `vim.lsp.rpc.start` with an in-process Harper server that reports `RepeatedWords` and `SpellCheck` diagnostics, honors linter switches from `workspace/didChangeConfiguration`, and answers code actions, so Harper tests never need an installed `harper-ls`. Configure `harper.cmd = { vim.v.progpath }` so Forge finds an executable. |
| `plan_review_host.lua` | `start({ lines })` answers PlanReview's host requests with a mock plan host that presents the lines, stores saved annotations, and holds each question until the case calls `answer(index, body)` or `fail(index, message)`. `open()` opens the review through the native controller, so close and reopen cases need no real host. |
| `git_repository.lua` | `create({ path, branch, bare, files, message })` builds a fixture repository with a fixed identity, and `run(arguments, { text })` fails the case on a nonzero exit. |

## Suites

The `lua-test` and `lua-host-test` adapters accept discovered test IDs or affected repository paths. Run editor integration cases with `lua-test`, including cases using mocks, recordings or real Git. Use `lua-host-test` after `rust-build` for provider smoke cases and the Status case that checks external worktree and index writes while the view stays focused.

Keep the smoke cases in `integration/views/harness/provider_smoke.test.lua` relative to the Forge test directory. The cases are `smoke_codex`, `smoke_claude`, `smoke_copilot` and `smoke_antigravity`. When adding a selectable provider, add one smoke case with `-- requires-forge-host` immediately above its top-level declaration. The marker assigns the case to the host partition during discovery and execution.

A changed test file selects its own cases. Pass a changed Forge source file through `--affected` outside Harness or select the affected path through a configured check. The runner chooses the nearest integration area that mirrors the source file or an ancestor. If no area matches, the selection covers the Forge test directory. Changes to shared test support or the runner can select the whole suite.

## Run a fixture

Inside Harness, run `lua-test` for ordinary editor verification. Run `lua-host-test` after a current `rust-build` when verifying the provider smoke suite. See [Building and testing](building-and-testing.md).

Outside Harness, run `.forge/checks/lua-tests.nu` from the repository root. It starts each Forge case in its own headless Neovim with `-u NONE`, the repository’s Lua modules and pinned mini.test on `runtimepath`. The watchdog allows five seconds for each case, including hooks and teardown, and kills the process tree if Neovim stops responding.

Use a test path, a suite name, or `name::case` for a scoped run. A bare test name matches all files with that name without the `.test.lua` suffix. A source directory selects the matching integration area. Use `--affected` for source file paths.

```nu
nu .forge/checks/lua-tests.nu nvim/lua/forge/tests/integration/views/plan_review/plan_review.test.lua
nu .forge/checks/lua-tests.nu client::publication_replay
nu .forge/checks/lua-tests.nu --suite status
nu .forge/checks/lua-tests.nu --affected nvim/lua/forge/client.lua
nu .forge/checks/lua-tests.nu --suite text --filter 'harper|stale_reply'
```

`--filter` matches a regular expression against each `path::case` entry. Without a selector, the runner covers all plugin suites. Use `nu .forge/checks/lua-tests.nu --help` for additional selectors.

The runner prints each test's result and duration as it finishes, then the slowest tests and a pass and fail count, and exits nonzero when any test fails. `--list` prints the selection without running it. Every case must finish within the five-second limit, and there are no per-test exceptions. A test that exceeds it because it waits on the real clock or hangs must be fixed with a deterministic signal or removed.

`--lua` runs the given Lua before each selected test loads, for ad hoc setup such as `vim.g` values.

## Run a provider smoke test

Build the development executable and make `node` available on `PATH` before running the provider smoke tests. Outside Harness, select the smoke file or a single case from the repository root.

```nu
nu .forge/checks/lua-tests.nu provider_smoke
nu .forge/checks/lua-tests.nu provider_smoke::smoke_codex
```

Each case opens Harness with its selected provider, submits one prompt, and checks that the peer's reply appears in the transcript. The scripted peers under `tests/fixtures/provider_smoke/` run offline. Keep provider lifecycle permutations in Rust and use controlled Lua responses for editor regressions.

## Place fixture workspaces

A fixture never creates its workspace, data directory, or retained evidence inside the checkout. Git reports a nested repository as a single untracked entry, so a fixture workspace left in the checkout shows up in every later status, checkpoint, and Harness session of that checkout. Use `vim.fn.tempname()` for state that may disappear with the Neovim process, which deletes that directory on exit.

## Replay recorded host payloads

A Lua adapter test that replays host responses reads them from a recorded fixture committed under `nvim/lua/forge/tests/fixtures/protocol/`. A Rust test never writes a file that a Lua test reads. Generated files make the Lua test depend on which Rust tests ran last, they go stale silently when the wire format changes, and they land in the checkout.

The Rust test that produces the same payload checks the recording instead of writing it. It passes its output to `forge_test_support::protocol::assert_matches_recording`, which normalizes microsecond timings, UUIDs, and workspace paths, then compares the result with the committed file. On a mismatch the test writes the new output under the OS temporary directory's `forge/recorded-fixtures` folder and fails with the command that copies it over the recording. Nothing rewrites a recording automatically.

Any change to a payload the host sends to Lua must keep its recordings current in the same change:

1. Run the Rust tests for the changed area. A failing recording check names the fixture and its candidate file.
2. Read the difference between the candidate and the recording, and confirm that each change is intended.
3. Copy the candidate over the recording with the command the failure printed.
4. Run the Lua tests that read the fixture, and update their expectations when the payload's meaning changed.

| Recording | Rust check | Lua reader |
|---|---|---|
| `status-semantic.json` | `forge-git-status` `linked_status_diff_controls_publish_matching_bodies_and_protocol_fixture` | `integration/views/status/status.test.lua` |
| `status-origin.json` | `forge-git-status` `displayed_group_selects_the_same_edits_from_each_row` | `integration/views/status/status.test.lua` |
| `status-discussion-snapshot.json`, `status-discussion-placement.json` | `forge` `status_snapshot_uses_the_displayed_side_and_maps_after_reopening` | `integration/views/status/status.test.lua` |
| `status-gap.json` | `forge-git-status` `status_gap_rejects_stale_requests_and_expands_from_both_ends` | `integration/views/status/status.test.lua` |
| `status-worktrees.json` | `forge-git-status` `linked_picker_omits_bare_storage_tags_symbolic_aliases_and_prunable_entries` | `unit/views/status/worktree.test.lua`, `integration/views/status/status.test.lua` |
| `worktree-confirm.json` | `forge-git-status` `removal_requires_consent_for_exact_staged_unstaged_and_untracked_changes` | `integration/views/status/status.test.lua` |
| `worktree-removed.json` | `forge-git-status` `removal_keeps_the_branch_and_refuses_the_invoking_checkout` | `integration/views/status/status.test.lua` |
| `buffer-diff-gaps.json` | `forge-buffer` `embedded_diff_gaps_follow_their_gutters` | `integration/buffer/buffer.test.lua` |
| `timeline-gap.json` | `forge-harness` `timeline_gap_uses_captured_context_and_rejects_replay` | `integration/views/harness/harness.test.lua`, `integration/buffer/buffer.test.lua` |
| `standalone-thread-link.json` | `forge-harness-service` `standalone_discussion_reuses_the_read_only_reservation` | `integration/views/status/status.test.lua` |
| `initial-model.json` | `forge-harness-service` `defaults_configured_before_opening_apply_to_the_first_session` | `integration/views/status/status.test.lua` |
| `discussion-progress.json` | `forge-harness` `discussion_progress_keeps_tools_and_thought_on_the_working_row` | `integration/views/status/status.test.lua` |
| `discussion-response.json` | `forge-harness-service` `status_request_follows_only_its_exchange_in_the_active_session` | `integration/views/status/status.test.lua` |
| `saved-diff-controls.json` | `forge-source-view` `saved_diff_controls_preserve_unclassified_patch_and_independent_options` | `integration/buffer/buffer.test.lua` |
| `buffer-row-append.json` | `forge-transcript` `row_append_patch_matches_editor_recording` | `integration/buffer/buffer.test.lua` |
| `signed-response.json` | `forge-transcript` `signed_response_screen_recording` | `integration/views/harness/harness.test.lua` |
| `issue-preview.json` | `forge-github-issues` `issue_preview_uses_cached_conversation_without_replacing_open_editor` | `integration/views/picker/picker.test.lua` |
| `review-semantic.json` | `forge-github-review` `file_diff_controls_share_visibility_and_preserve_lazy_source_actions` | `integration/review_document/review_document.test.lua`, `integration/views/picker/picker.test.lua` |
| `plan-review-behavior-signature.json` | `forge-harness-service` `saved_signature_retains_the_baseline_comment_anchor` | `integration/views/plan_review/plan_review.test.lua` |
| `review-commit-semantic.json` | `forge-github-review` `commit_diff_controls_isolate_immutable_sources_and_preserve_them_on_refresh` | `integration/review_document/review_document.test.lua` |
| `notification.json` | `forge-github` `repository_notification_page_preserves_thread_identity_and_subject_links` | `integration/notifications/notifications.test.lua` |
| `cache-usage.json` | `forge` `empty_cache_snapshot_matches_editor_recording` | `integration/views/cache/cache.test.lua` |
| `check-approval-review.json` | none | `integration/views/harness/harness_approval.test.lua` |
| `status-layout.json` | `forge-harness` `selected_check_tree_matches_editor_recording` | `integration/views/harness/harness.test.lua` |
| `status-agents.json` | `forge-harness` `running_agents_render_tool_summary_and_reasoning` | `integration/views/harness/harness.test.lua` |
| `status-stopping.json` | `forge-harness` `stopping_parent_keeps_the_waiting_rows_and_marks_the_stop` | `integration/views/harness/harness.test.lua` |
| `status-handoff.json` | `forge-harness` `hand_off_reads_working_without_a_clock_and_carries_the_hand_off_flag` | `integration/views/harness/harness.test.lua` |
| `model-jumplist.json` | `forge-harness-storage` `model_jumplist_preserves_order_and_rejects_stale_edits` | `integration/views/harness/harness.test.lua` |
| `session-token-spend.json` | `forge-harness-service` `session_token_spend_matches_editor_recording` | `integration/views/harness/harness.test.lua` |
| `session-usage-breakdown.json` | `forge-harness` `usage_breakdown_matches_editor_recording` | `integration/views/harness/harness.test.lua` |
| `lsp-lua-selection.json` | none | `integration/lsp/lsp.test.lua` |
| `lsp-diagnostic-refresh.json` | `forge-harness` `diagnostic_refresh_matches_editor_recording` | `integration/lsp/lsp.test.lua` |

When a payload lacks a Rust check that compares its recording, capture a new payload from the host as part of the change or add a Rust check that produces it.

## Control reply timing

Call `mock_client.new()` inside a case to install a scripted client. It starts connected and restores the client functions when the case ends. Register routes before opening the view. Use a bound `forge.rpc` operation or its method string. Unregistered requests fail the case.

```lua
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local rpc = require("forge.rpc")
local host = mock_client.new()
host:defer(rpc.cache_usage)
local id = require("forge.views.cache").open()
local pending = host:take(rpc.cache_usage)
pending:reply(mock_client.recording("cache-usage.json"))
MiniTest.expect.equality(vim.bo[id].readonly, true)
```

`take` waits for the oldest unclaimed pending request for that operation. Keep separate handles to reply out of order. Each accepts progress updates followed by one `reply(value)` or `fail(message, detail)`. Use `respond(operation, value)` for immediate replies or `handle(operation, function(request) ... end)` to inspect `request.spec` and choose a response. The client keeps snapshots in `host.requests`. Drain scheduled work before calling `host:expect_no_request(operation)`.

Deliver session events with `host:publish(event, payload, session_id)` and document updates with `host:publish_document(document, event, update)`. Supply the exact payload the editor should consume. The mock never calculates a domain transition. `disconnect(reason)` notifies subscribers and fails outstanding requests. `reconnect()` advances the host generation.

Give the test control of asynchronous work at the client boundary. Capture the reply callback for the operation under test, perform the editor action while that reply is pending, then deliver the response. Use `wait_until` with the expected buffer, cursor or view change as its condition. For a stale-reply regression, deliver the replies out of order and drain scheduled work before checking which result remains visible.

## Observe state and activity

Wait for the concrete transcript, plan, or question state the case expects. A reply to `session.active.prompt.submit` establishes admission. The transcript can update later. A mocked client can call `set_busy` in `support/activity.lua` to advance the activity revision as a host publication would.

Use the controller to synchronize a live session. A direct `session.active.state.get` call consumes the publication page the reply carries. Discarding that page leaves the view waiting for events the host has already delivered.
