---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/lua/forge/tests/**/*'
---
# Forge editor tests

- **Provider smoke tests:** The host suite includes `provider_smoke.test.lua` and the marked Status worktree cases. Keep exactly one prompt-to-transcript smoke per selectable provider with a scripted offline peer. Do not add live-host cases for features or regressions.
- **Lua tests jump to the behavior:** A Lua test reaches the state it verifies directly through mocks, then exercises only the behavior under test. Answer `forge.client` requests through `tests/support/mock_client.lua`, stub the module's collaborators with `stub.lua`, and replace external converters, processes, and clocks with a mock that returns fixed output, instead of driving the real host, a full planner turn, or an installed tool to get there. Use real Git only to verify Git behavior. A test covers its own module, so it never depends on the user's Neovim configuration: use the runner’s `-u NONE` editor and send built-in keys such as `gk` rather than personal mappings. Do not start nested Neovim processes.
- **Forge integration tests:** Put every Forge Lua case under `nvim/lua/forge/tests/integration/`, including cases backed by a mock client or recorded payload. Keep cases in the file named for the source area, such as `views/status/status.test.lua` for `views/status/` and `client/client.test.lua` for `client.lua`. Test an observable editor effect such as buffer text, focus, or a command users can invoke. Use Rust tests for host behavior. Each case already runs in a fresh headless Neovim. Use its buffers, keys and screen directly. Never launch another editor from a Forge test.
- **Running Lua tests.** Use `lua-test` for host-free cases and `lua-host-test` after `rust-build` for `-- requires-forge-host` cases. Select by discovered ID or affected path. Outside Harness, see `nvim/contributing/forge/editor-tests.md`.
