# Editor tests

Forge's Lua tests exercise editor behavior in a fresh headless Neovim. For example, a Stop test can check that the composer preserves newer text. The [host tests](building-and-testing.md#test-design) check which messages survive cancellation.

## Test layout

The [integration directory](../../lua/forge/tests/integration/) mirrors the editor feature that owns each interaction. Test files end in `.test.lua` and return a `mini.test` set. The runner discovers top-level declarations of the form `T["name"] = function() ... end` at column zero.

### Isolation

Load helpers by repository path at file scope before changing directories. Require plugin modules inside cases or hooks. Register `MiniTest.finally` cleanup in the case body because a callback registered in a setup hook runs when the hook returns. Wrap fallible cleanup in `pcall` so one failure cannot prevent later cleanup.

### Editor interaction

Use the current Neovim's mappings, buffers and windows. For a layout test, set `vim.o.columns` and `vim.o.lines` and redraw before checking screen cells. For asynchronous updates, wait for the visible result. To verify that a late reply had no effect, deliver it and drain scheduled work before inspecting the view.

### Shared helpers

The [support directory](../../lua/forge/tests/support/) contains helpers for common boundaries.

| Helpers | Purpose |
| --- | --- |
| `keymap.lua`, `buffer.lua` | Invoke mappings, feed keys and inspect buffer text |
| `stub.lua`, `notify.lua` | Replace a collaborator or capture notifications for one case |
| `wait.lua`, `isolation.lua` | Wait for a condition or drain scheduled work |
| `mock_client.lua`, `harness_controller.lua` | Script host replies and open Harness at a known state |
| `harper_server.lua`, `plan_review_host.lua` | Control diagnostics and review responses |
| `temp.lua`, `git_repository.lua` | Create disposable files and Git repositories |

## Suites

Most cases use a scripted client or recorded host payload. A `-- requires-forge-host` marker immediately before a declaration identifies cases needing the [development executable](building-and-testing.md#build). These include provider smoke tests and Status cases covering worktree copies and external writes. Use `--list` to inspect a selection before running it.

## Run a fixture

Run the [Lua runner](../../../.forge/checks/lua-tests.nu) from the repository root. It starts Forge cases with `-u NONE`, the repository's Lua modules and pinned mini.test. The five-second limit includes hooks and cleanup.

```nu
nu .forge/checks/lua-tests.nu nvim/lua/forge/tests/integration/views/plan_review/plan_review.test.lua
nu .forge/checks/lua-tests.nu client::publication_replay
nu .forge/checks/lua-tests.nu --suite status --list
nu .forge/checks/lua-tests.nu --affected nvim/lua/forge/client.lua
nu .forge/checks/lua-tests.nu --suite text --filter 'harper|stale_reply'
```

Without a selector the runner covers all plugins. `--affected` selects the nearest matching integration area. Changes to shared helpers can select the entire suite. `--filter` matches a regular expression against `path::case`. `--lua` supplies setup code before each test loads.

## Run a provider smoke test

Build the host and make `node` available on `PATH`. Each [smoke case](../../lua/forge/tests/integration/views/harness/provider_smoke.test.lua) opens Harness, sends one prompt through the native adapter to a scripted offline peer and checks that the transcript shows its reply.

```nu
nu .forge/checks/lua-tests.nu provider_smoke
nu .forge/checks/lua-tests.nu provider_smoke::smoke_codex
```

## Place fixture workspaces

A nested fixture repository appears in later Git status and checkpoint captures. Keep workspaces, data and evidence outside the checkout. Use `vim.fn.tempname()` for disposable state. The [evidence directory helper](../../lua/forge/tests/support/evidence_directory.lua) keeps failed runs under the system temporary directory's `forge` folder and removes successful runs.

## Replay recorded host payloads

Rust and Lua share [committed recordings](../../lua/forge/tests/fixtures/protocol/), so either suite can run first. Rust's `assert_matches_recording` normalizes volatile fields and compares the host output with the recording. A mismatch writes a candidate under `forge/recorded-fixtures` in the test's temporary directory and prints a copy command.

To update a recording, find the producer and readers by filename. For example, from the repository root run the following search.

```nu
rg -n -F 'cache-usage.json' nvim/rust/forge nvim/lua/forge/tests
```

Run the producing Rust test, review the differences and use the printed copy command only for intended changes. Rerun the producer and all Lua readers. Where no producer test exists, capture the host response or add a comparison to the owning Rust suite.

## Control reply timing

The [cache fixture](../../lua/forge/tests/integration/views/cache/cache.test.lua) holds the initial response until after a refresh. These calls illustrate how it delivers the newer reply first.

```lua
local host = mock_client.new()
host:defer(rpc.cache_usage)
local id = require("forge.views.cache").open()
local initial = host:take(rpc.cache_usage)
keymap.invoke("r", { buffer = id })
host:take(rpc.cache_usage):reply(mock_client.recording("cache-usage.json"))
initial:fail("obsolete")
MiniTest.expect.equality(buffer.find_row(id, "Root trees") ~= nil, true)
```

Register routes before opening the view. `take` returns the oldest unclaimed pending request for the operation. Each handle accepts progress updates followed by one reply or failure. Use `respond` for fixed responses and `handle` to inspect a request. Unregistered requests fail the case.

## Observe state and activity

A successful prompt submission confirms admission. The transcript can change later. The mock client can publish session events or document updates, and `support/activity.lua` can advance the busy-state revision. For live sessions, let the controller synchronize the view. A separate `session.active.state.get` call consumes the page it receives, so discarding that reply can leave the editor waiting for events already delivered.
