---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/rust/forge/**/tests/**/*'
  - 'nvim/rust/forge/**/tests.rs'
  - 'nvim/rust/forge/**/test_support.rs'
  - 'nvim/rust/forge/crates/forge-test/**/*'
  - 'nvim/rust/forge/crates/forge-test-support/**/*'
  - 'nvim/rust/forge/crates/forge-protocol-fixtures/**/*'
  - 'nvim/rust/forge/crates/forge-provider-fixtures/**/*'
  - 'nvim/rust/forge/crates/forge-provider-mock/**/*'
  - 'nvim/rust/forge/.config/nextest.toml'
  - 'nvim/lua/forge/tests/**/*'
---
# Forge tests

- **Interaction bugs:** Reproduce host regressions in Rust integration tests with `MockProvider`. Reproduce editor regressions in host-free Lua integration tests. Confirm the failing assertion before fixing the bug.
- **No real-time waits:** Never make a test wait on the real clock for a timeout, deadline, or expiry to elapse. Such tests are slow and flaky. Test timeouts deterministically through a paused Tokio clock (`start_paused` with `advance`) or a mock at an existing production boundary, such as a mock provider that never answers. When neither reaches the timeout path, leave that path untested rather than adding a hook for it. Outer guards that bound a hung test remain allowed.
- **Bad states come from mocks:** Reach a failure state such as lock contention, SQLite busy, an expired deadline, channel saturation, or a slow or stuck process by pushing it directly through a mock or a paused clock at an existing boundary. Never create the real condition, because a test that manufactures real contention or volume is slow and its timing varies with machine load.
- **No processes in Rust tests:** Rust tests never launch a shell, and launch `git` or another program only when that process is what the test verifies, such as process ownership, real Git object identity, or the `forge` binary over stdio. `CheckSupervisor` launches every check command as a real process, so Rust tests never run check commands; test check configuration, selection, and gating with no commands. Prepare fixture repositories without launching Git.
- **Test runner and duration:** Run Rust tests with `cargo nextest run --cargo-profile dev --locked`, never `cargo test`, except `cargo test --doc` for doctests. Each Rust test must finish in well under a second; nextest terminates any test at five seconds. Run Lua tests only with `nu .forge/checks/lua-tests.nu`, never a hand-written `nvim -l` command; the Neovim rule describes the unit and integration test layout and how to select tests, and `--lua` supplies setup for parameterized fixtures. The runner kills any test's process tree at five seconds. Fix or remove a slow test. A Rust suite may get a timeout exception in `nvim/rust/forge/.config/nextest.toml`, matched by binary or module, only when its shared slow cost is what it verifies, such as the real `forge` executable or a real Git view of the worktree, or when its tests guard high-value invariants that no faster test covers; the exception must state that reason, and a slow test that meets neither bar is deleted. Lua tests get no exceptions.
- **Flaky tests:** Fix or remove a flaky test. Never rerun it to measure or work around its flakiness.
- **Fixture directories:** Fixtures never create workspaces, data, or evidence inside the checkout, because a nested fixture repository surfaces in every later status, checkpoint, and Harness session of that checkout. Use `vim.fn.tempname()` for disposable state. Take retained evidence from `nvim/lua/forge/tests/support/evidence_directory.lua`, which places it under the OS temporary directory's `forge` subdirectory and removes it after a passing run. See "Place fixture workspaces" in `nvim/contributing/forge/editor-tests.md`.
- **Rust-to-Lua fixtures:** A Rust test never writes a file that a Lua test reads. Lua tests replay host payloads from recordings committed under `nvim/lua/forge/tests/fixtures/protocol/`, and the Rust test that produces a payload compares its output with the recording through `forge_test_support::protocol::assert_matches_recording`. Any change to a payload the host sends to Lua must re-record and review the affected recordings, then rerun the Lua tests that read them, in the same change; see "Replay recorded host payloads" in `nvim/contributing/forge/editor-tests.md`.
- **Error handling.** Exercise operation and cleanup failures separately and together. Check failed retries and the diagnostics available after reopening saved results.
