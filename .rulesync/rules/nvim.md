---
targets: ["claudecode", "copilotcli", "antigravity-cli"]
globs:
  - 'nvim/**/*.lua'
  - 'nvim/.luarc.json'
  - 'nvim/lazy-lock.json'
---
# Neovim Configuration

Use the `neovim-lua-dev` skill for all Lua and Neovim plugin work. It owns cursor and selection preservation, live-editor safety, LuaLS annotations, asynchronous processes, and failure notifications.

- **Avoid flicker.** Prefer a short wait for a stable first frame when fast asynchronous work would immediately replace or rearrange what the user sees. Show the result as soon as it is ready. Wait at least 100 ms before showing any loading text. Keep existing content visible during refreshes and let Neovim process input while waiting.
