---
name: neovim-lua-dev
description: >-
  Develop, structure, and debug Lua and Neovim plugin code with modular
  architecture and asynchronous I/O, and drive running Neovim instances over
  RPC. Use when authoring or refactoring Neovim plugins (module layout,
  configuration schemas, keymaps, autocmds, user commands, Tree-sitter, folds,
  decoration providers, asynchronous process execution) or inspecting live
  editor state via the $NVIM socket.
targets:
  - '*'
---

# Neovim & Lua Development

Author and refactor Neovim plugins in Lua and inspect running Neovim instances over RPC.

## Editor process ownership

`nvim --remote-ui --server <socket>` controls the existing editor at that socket. If that editor hosts the agent, quitting it also terminates the agent's session.

For interactive reproduction, use the `tui-test` skill. Start Neovim in a dedicated `tui-test` session with a unique `--listen` address and isolated session storage. Record its PID and socket, verify `vim.fn.getpid()`, `vim.v.servername`, and `vim.fn.getcwd()` over RPC before sending input, and terminate only the process created for that test. Never assume default Vim keybindings: inspect active mode and mappings before sending keys, use explicit RPC window selection, and finish observation with `:detach` rather than quitting the editor.

## Lua language standards

- **Scope and modules:** Declare `local` variables explicitly and return a module table (`local M = {} ... return M`) to leverage `package.loaded` caching.
- **Type annotations:** Use LuaLS annotations (`---@class`, `---@field`, `---@alias`, `---@param`, `---@return`, `---@type`). Do not expose public APIs as untyped `table`.
- **Objects and returns:** Use metatables with `__index` and colon syntax (`obj:method()`) when instance state (`self`) is required. Prefer a single return value (or return a table for multiple properties to prevent constructor truncation).
- **Explicit nil and errors:** Use `false` for cached empty states to distinguish from unset `nil`. Protect fallible boundaries with `pcall`/`xpcall`, return `nil, err_msg` from fallible helpers, and report user-facing failures via `vim.notify`.
- **Notification policy:** Use `vim.notify` only for failures and progress on ongoing work, never for ordinary successes, mode toggles, or empty lists. Show persistent state in the owning buffer, winbar, or picker.
- **LuaJIT performance:** Use numeric `for` loops in hot paths, keep call sites monomorphic, and avoid allocating closures inside loops.

## Neovim plugin architecture

- **Configuration and commands:** Merge user options in `setup(opts)` via `vim.tbl_deep_extend("force", defaults, opts)` and drive keymaps from data-driven command specs rather than branching on view types.
- **Asynchronous processes:** Use `vim.system({ ... }, { text = true, stdout = true, stderr = true }, callback)` and schedule UI updates with `vim.schedule()`. Never call synchronous `vim.fn.system()` or `vim.system():wait()` in render loops, keymaps, autocmds, or cursor events. Check binary presence with `vim.fn.executable("cmd") == 1`. Report nonzero exits and invalid payloads via `vim.notify` and distinguish failed requests from empty results.
- **Tree-sitter and viewport rendering:** Parse syntax trees asynchronously via `LanguageTree:parse(range, on_parse)`, rendering initial text first and upgrading highlights in the callback. Store logical lines as real buffer text (preserving native search, marks, undo, and folds), use persistent extmarks for structural layout (headers, fold boundaries, `virt_text`), and use `nvim_set_decoration_provider` (`on_line` with `ephemeral = true`) for viewport-only syntax and diff styling so marks do not accumulate.
- **Cursor, viewport, and selection preservation:** Finish async loading first. Capture each affected window's cursor, viewport, and active Visual/Select anchor immediately before applying synchronous text or fold changes, then restore them in that same non-yielding commit (clamping removed rows and shortened UTF-8 lines independently). Never carry restoration snapshots across callbacks, timers, or yields.
- **Jump history:** Record the source position immediately before an explicit go-to (`normal! m'` for same-window jumps, and link destination jump-back to origin across windows or tabs because Neovim keeps a separate jumplist per window). Never record failed, superseded, or passive moves.
- **Window options, buffers, and modal cursors:** Scope window options explicitly with `vim.wo[win_id]` (not `vim.wo[0]`). Use `vim.cmd.edit` when plugins like LSP or gitsigns must attach (`nvim_win_set_buf` skips `BufRead`/`FileType`), bind display setup to `BufEnter`/`BufWinEnter`, and save/restore `vim.o.guicursor` when hiding the cursor in modal buffers.

## Live editor RPC verification

Read [references/live-nvim-rpc.md](references/live-nvim-rpc.md) before driving a live editor over `$NVIM` (`--remote-expr`, `--remote-send`, socket verification, and `NVIM_APPNAME` filtering). Use the `tui-test` skill for interactive terminal testing, screenshots, or cell-style checks.
