---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/plugins/forge/rust/**/tests/**/*'
  - 'nvim/plugins/forge/rust/**/tests.rs'
  - 'nvim/plugins/forge/rust/**/test_support.rs'
  - 'nvim/plugins/forge/rust/crates/forge-test/**/*'
  - 'nvim/plugins/forge/rust/crates/forge-test-support/**/*'
  - 'nvim/plugins/forge/rust/crates/forge-protocol-fixtures/**/*'
  - 'nvim/plugins/forge/rust/crates/forge-provider-fixtures/**/*'
  - 'nvim/plugins/forge/rust/crates/forge-provider-mock/**/*'
  - 'nvim/plugins/forge/rust/.config/nextest.toml'
  - 'nvim/plugins/forge/tests/**/*'
---
# Forge tests

Follow the global `testing` skill alongside these Forge-specific rules:

- **Interaction bugs:** Reproduce host regressions in Rust integration tests with `MockProvider`. Reproduce editor regressions in host-free Lua integration tests. Confirm the failing assertion before fixing the bug.
- **No processes in Rust tests:** Rust tests never launch a shell, and launch `git` or another program only when that process is what the test verifies (such as process ownership, real Git object identity, or the `forge` binary over stdio). `CheckSupervisor` launches every check command as a real process, so Rust tests never run check commands: test check configuration, selection, and gating with no commands. Prepare fixture repositories without launching Git.
- **Test runners and 5-second limits:** Run Rust tests with `cargo nextest run --cargo-profile dev --locked`, never `cargo test` (except `cargo test --doc` for doctests). Each Rust test must finish well under one second (nextest terminates tests at five seconds). A Rust suite may get a timeout exception in `nvim/plugins/forge/rust/.config/nextest.toml` only when its shared slow cost is what it verifies (such as the real `forge` executable or a real Git worktree) or guards high-value invariants no faster test covers, stating the reason. Run Lua tests via `lua-test` (`lua-host-test` after `rust-build` for `-- requires-forge-host` cases), or outside Harness with `nu .forge/checks/lua-tests.nu`, never hand-written `nvim -l`. The Lua runner kills any test process tree at five seconds with no exceptions.
- **Forge Lua tests (integration only):** Put every Forge Lua case under `nvim/plugins/forge/tests/integration/` in the file matching the source area (such as `views/status/status.test.lua` or `client/client.test.lua`). Reach the target state directly through `tests/support/mock_client.lua` and `stub.lua`, using real Git only to verify Git behavior. Run under the runner's `-u NONE` editor with built-in keys (`gk`) rather than personal mappings. Never launch another Neovim inside a test. Host-free cases in `views/status/status.test.lua` share one Neovim, so restore any state outside the coverage of `isolation.hooks()`.
- **Provider smoke tests:** Keep live-host Lua tests limited to the marked Status worktree cases and `provider_smoke.test.lua` (exactly one prompt-to-transcript smoke per selectable provider with a scripted offline peer). Never tag ordinary feature or regression tests with `-- requires-forge-host`.
- **Fixture directories:** Never create workspaces, data, or evidence inside the checkout, because nested fixture repositories appear in later status, checkpoint, and Harness sessions. Use `vim.fn.tempname()` for disposable state and `nvim/plugins/forge/tests/support/evidence_directory.lua` for retained evidence. See `nvim/plugins/forge/contributing/editor-tests.md`.
- **Rust-to-Lua protocol recordings:** Rust tests never write files that Lua tests read. Lua tests replay committed host recordings under `nvim/plugins/forge/tests/fixtures/protocol/`, and Rust tests verify payloads with `forge_test_support::protocol::assert_matches_recording`. Any wire payload change must re-record, review, and rerun affected Lua tests in the same change.
- **Error handling:** Exercise operation and cleanup failures separately and together, including failed retries and diagnostics available after reopening saved results.
