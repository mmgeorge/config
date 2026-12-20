---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/plugins/forge/lua/forge/**/*'
  - 'nvim/lua/plugins/forge.lua'
  - 'nvim/plugins/forge/lua/rust_sidecar/**/*'
---
# Forge editor

- **Forge history:** Use the host's catalog and APIs for saved sessions. Neovim does not open or migrate the history database.
- **Shared controls:** Reuse the existing control, picker field, or status command spec before adding a view-specific one, and extend the shared component when it lacks a capability. Derive mappings, hints, and `?` help from the shared command spec in `init.lua`, never from hardcoded key text.
- **Prompt editors:** Every Forge buffer that authors input for an agent uses the shared prompt editor. The view supplies the receiving session, profile, or invocation. Add attachment editing, completion, model controls, picker actions, and their help through the shared prompt code so every eligible editor receives them. A new prompt carries its selected sources and skills through its save and send path.
- **`init.lua` locals:** `init.lua` sits at Lua's limit of 200 locals per chunk. Attach new file-scope helpers to the module table instead of declaring them `local`.
- **Stable status publication:** Retain the last usable status while asynchronous work prepares its successor. Publish the next operation only when it starts, and the final result when it settles. Never clear progress rows or insert transient placeholders such as `Preparing next check` between operations.
- **Live Neovim safety:** This config maps Normal-mode `Ctrl+W` to `:qa!`. Never assume default Vim window keys when driving a live editor over RPC.
- **LuaLS check:** Use `lua-language-check` in Harness. Outside Harness, check the whole plugin with `lua-language-server --check nvim/plugins/forge/lua/forge --logpath <scratch directory outside the repository>`, using the scoop build, because the Mason build crashes on `--check`. After a refactor that moves files with `git mv`, run `:LspRestart` to clear duplicate warnings from the stale index.
