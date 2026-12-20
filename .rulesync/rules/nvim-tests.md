---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/plugins/**/tests/**/*'
  - '.forge/checks/lua-tests.nu'
---
# Neovim tests

- **Test layout:** Each plugin keeps its tests in `nvim/plugins/<plugin>/tests/`. Auxiliary Lua modules may keep tests beside their source under `lua/<module>/tests/`. A test file ends in `.test.lua` and returns a `MiniTest.new_set()`. Load the `mini-test` skill before writing tests. Declare each case as `T["name"] = function() ... end` at column zero for discovery. Keep shared helpers in `tests/support/`, fixture data and manual scripts in `tests/fixtures/`, and notes in `tests/plans/`.
- **Unit tests outside Forge:** Keep unit tests under `tests/unit/` at the source file’s mirrored path. Add cases to the existing file and move it when its source file moves. All cases in a unit shard share one Neovim, so its hooks must restore editor and module state after each case.
- **Isolation and cleanup:** Load shared test helpers by repository path at file scope before changing directory. Require plugin modules inside cases or hooks. Stop work started by a case and register cleanup with `MiniTest.finally` from the case body. Wrap fallible cleanup in `pcall` because mini.test runs those callbacks unprotected. Use `MiniTest.expect.equality` and `MiniTest.expect.error` and reuse the helpers described in `nvim/plugins/forge/contributing/editor-tests.md`.
- **Running Lua tests:** Inside Harness, use configured checks. Outside Harness, run `.forge/checks/lua-tests.nu`.
