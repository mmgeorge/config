---
globs:
  - 'nvim/**/*'
---
# Neovim Configuration

Use the `neovim-lua-dev` skill for all Lua and Neovim plugin work. It owns cursor and selection preservation, live-editor safety, LuaLS annotations, asynchronous processes, and failure notifications.

- **Avoid flicker.** Prefer a short wait for a stable first frame when fast asynchronous work would immediately replace or rearrange what the user sees. Show the result as soon as it is ready. Wait at least 100 ms before showing any loading text. Keep existing content visible during refreshes and let Neovim process input while waiting.
- **Forge history:** Use the host's catalog and APIs for saved sessions. Neovim does not open or migrate the history database.
- **Test layout:** Each plugin keeps its tests in `nvim/lua/<plugin>/tests/`. A test file ends in `.test.lua` and returns a `MiniTest.new_set()`. Load the `mini-test` skill before writing tests. Declare each case as `T["name"] = function() ... end` at column zero for discovery. Keep shared helpers in `tests/support/`, fixture data and manual scripts in `tests/fixtures/`, and notes in `tests/plans/`.
- **Forge integration tests:** Put every Forge Lua case under `nvim/lua/forge/tests/integration/`, including cases backed by a mock client or recorded payload. Keep cases in the file named for the source area, such as `views/status/status.test.lua` for `views/status/` and `client/client.test.lua` for `client.lua`. Test an observable editor effect such as buffer text, focus, or a command users can invoke. Use Rust tests for host behavior. Each case already runs in a fresh headless Neovim. Use its buffers, keys and screen directly. Never launch another editor from a Forge test.
- **Unit tests in other plugins:** Keep unit tests under `tests/unit/` at the source file’s mirrored path. Add cases to the existing file and move it when its source file moves. All cases in a unit shard share one Neovim, so its hooks must restore editor and module state after each case.
- **Isolation and cleanup:** Load shared test helpers by repository path at file scope before changing directory. Require plugin modules inside cases or hooks. Stop work started by a case and register cleanup with `MiniTest.finally` from the case body. Wrap fallible cleanup in `pcall` because mini.test runs those callbacks unprotected. Use `MiniTest.expect.equality` and `MiniTest.expect.error` and reuse the helpers described in `nvim/contributing/forge/editor-tests.md`.
- **Running Lua tests:** Inside Harness, use configured checks. Outside Harness, run `.forge/checks/lua-tests.nu`. Run `rust-build` before final verification of cases that launch Forge. Cases that use mocks can run between edits without a build. The runner starts a separate headless Neovim for each integration case and allows five seconds per case. Other plugins’ unit shards have a one-minute limit for the whole shard. Select a Forge case by test path, suite, or `name::case`. Pass changed source paths through `--affected`.

  ```nu
  nu .forge/checks/lua-tests.nu nvim/lua/forge/tests/integration/client/client.test.lua
  nu .forge/checks/lua-tests.nu client::publication_replay
  nu .forge/checks/lua-tests.nu --suite status
  nu .forge/checks/lua-tests.nu --affected nvim/lua/forge/client.lua
  nu .forge/checks/lua-tests.nu --filter 'harper|wordlist'
  nu .forge/checks/lua-tests.nu --list --suite client
  ```

  `--affected` selects the nearest integration area for a changed source file, or the plugin’s test directory when the file has no matching area. The runner also selects a mirrored unit test where one exists. Changes to shared test support or to the runner can select the whole suite.
- **LuaLS check:** Check the whole plugin with `lua-language-server --check nvim/lua/forge --logpath <scratch directory outside the repository>`, using the scoop build, because the Mason build crashes on `--check`. After a refactor that moves files with `git mv`, run `:LspRestart` to clear duplicate warnings from the stale index.
