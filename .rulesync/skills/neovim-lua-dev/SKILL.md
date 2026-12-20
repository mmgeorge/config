---
name: neovim-lua-dev
description: >-
  Develop, structure, and debug Lua and Neovim plugin code with modular architecture
  and asynchronous I/O, and drive running Neovim instances over RPC. Use when
  authoring or refactoring Neovim plugins (module layout, configuration schemas,
  keymaps, autocmds, user commands, Tree-sitter, folds, decoration providers,
  asynchronous process execution), integrating Trouble.nvim or Snacks.nvim diff
  renderers, or inspecting live editor state via the $NVIM socket.
targets:
  - '*'
---

# Neovim & Lua Development

This skill governs authoring and refactoring Neovim plugins in Lua and inspecting running Neovim instances over RPC.

Read the relevant reference file in `references/` before modifying complex subsystems.

## Editor Process Ownership

`nvim --remote-ui --server <socket>` controls the existing editor at that socket. If that editor hosts the agent, quitting the editor also terminates the agent's session.

For interactive reproduction, use the **`tui-test`** skill. Start Neovim in a dedicated `tui-test` session with a unique `--listen` address and isolated session storage. Record its process ID and socket, then verify `vim.fn.getpid()`, `vim.v.servername`, and `vim.fn.getcwd()` over RPC before sending input. Only terminate the process created for that test. If ownership is uncertain, use read-only RPC inspection until the target is identified.

Never assume default Vim keybindings. Inspect the current mode and effective mappings in the target buffer before sending keys. Use explicit RPC window selection for navigation. When observing an existing editor, finish with `:detach` on the observing UI. Do not use quit commands, close the attached terminal as cleanup, or kill the existing editor.

---

## Lua Language Standards

- **Scope Management:** Declare `local` variables explicitly at the top of scopes. Return a module table (`local M = {} ... return M`) to leverage `package.loaded` caching across callers.
- **Type Annotations:** Use EmmyLua/LuaLS annotations: `---@class` and `---@field` for table structures, `---@alias` for domain unions, `---@param` and `---@return` for public APIs, and `---@type` for module state and callback seams. Do not expose public APIs as untyped `table`.
- **Object Modeling:** Use metatables and `__index` for object orientation. Use colon syntax (`obj:method()`) when operations require instance state (`self`).
- **Return Conventions:** Prefer a single return value. Return a table when returning multiple properties to prevent truncation during constructor evaluation.
- **Explicit Nil Handling:** Distinguish between uninitialized keys and values explicitly set to `nil`. Use sentinel boolean values (`false`) for cached empty states.
- **Error Handling:** Use `pcall` or `xpcall` for protected execution. Return `nil, err_msg` from fallible helper functions and evaluate the primary return value. Report user-facing failures via `vim.notify`.
- **Notification Policy:** Use `vim.notify` only for failures and ongoing work that needs progress feedback. Do not notify for successful commands, ordinary mode or setting changes, empty lists, or other expected interactions. Show persistent state in the owning buffer, winbar, or picker. Use a transient message only when an immediate result has no persistent surface.
- **LuaJIT Optimization:** Use numeric `for` loops in hot paths, maintain monomorphic function call sites, and avoid allocating closures inside loop iterations.

## Neovim Plugin Architecture

- **Layered Module Structure:** Enforce inward dependency flow: `views/ -> render/ -> git/ -> infra/`. Structure `init.lua` as a thin facade (`setup`, `open*`), allowing internal modules to require peer modules directly. Isolate shared mutable state in a dependency-free session module.
- **Configuration Management:** Structure `setup(opts)` to merge user options via `vim.tbl_deep_extend("force", defaults, opts)`. Drive keymaps through data-driven command specifications rather than branching on view types.
- **Asynchronous Process Execution:** Use `vim.system({ ... }, { text = true, stdout = true, stderr = true }, callback)` for external Git and CLI processes. Never invoke synchronous `vim.fn.system()` or `vim.system():wait()` in render loops, keymap handlers, autocmds, or cursor events. Schedule UI updates with `vim.schedule()`. Verify tool presence with `vim.fn.executable("cmd") == 1`.
- **Failure Surface Propagation:** Route nonzero process exits, invalid JSON payloads, missing context, and aborted operations through `vim.notify` with full error text. Distinguish failed requests from empty result sets in logic and test assertions.
- **Tree-sitter Parsing:** Parse syntax trees asynchronously via `LanguageTree:parse(range, on_parse)`. Render initial text before parsing completes and upgrade highlighting in the callback.
- **Buffer Rendering and Viewports:** Store logical lines as actual buffer text to preserve native search, marks, undo history, and folding. Apply syntax highlighting lazily to the active viewport using `nvim_set_decoration_provider`.
- **Cursor and Viewport Preservation:** Finish asynchronous loading and preparation first. Capture each affected window's current cursor identity and viewport immediately before applying synchronous text or fold changes, then restore within that same non-yielding commit. Never carry restoration snapshots across requests, scheduled callbacks, timers, or coroutine yields. Capture action targets separately for stale-response validation. Save explicit navigation return positions only when actually leaving the source view.
- **Jump History:** Every explicit go-to command must record the source position immediately before moving. Use the native jumplist (`normal! m'` in the source window) for same-window jumps. When switching windows or tabs, also link the destination's jump-back command to the origin because Neovim keeps a separate jumplist per window. Do not record failed, superseded, or passive moves. Test the complete go-to and jump-back round trip.
- **Stable Status Publication:** Retain the last usable status while asynchronous work prepares its successor. Publish the next operation only when it starts, and publish the final result when the workflow settles. Do not clear progress rows or insert transient placeholders such as `Preparing next check` between operations. Preserve this rule across incremental updates and full snapshots. See `references/rendering-and-highlights.md` for handoff regression coverage.
- **Selection Preservation:** Capture the active Visual or Select anchor together with the cursor at the commit boundary. Restore both through the shared position resolver, preserving selection type and direction. Clamp removed rows and shortened UTF-8 lines independently so updates cannot expand the selection into newly appended content.
- **Window Option Scoping:** Target window options explicitly using `vim.wo[win_id]` rather than relying on current window defaults (`vim.wo[0]`).
- **Cursor Lifecycle in Focused TUIs:** Explicitly capture `vim.o.guicursor` when entering modal buffers, set a hidden cursor during focus, and restore the original cursor state on exit.
- **Buffer Initialization:** Use `vim.cmd.edit` when editor plugins (such as LSP or gitsigns) must attach, as `nvim_win_set_buf` does not trigger `BufRead` or `FileType` autocmds.
- **Display Re-entry:** Bind buffer display setup to `BufEnter` or `BufWinEnter` events so configuration re-applies across window switches and session restoration.

## Live Editor RPC Verification

Before driving a live editor, read `references/live-nvim-rpc.md`. This configuration maps Normal-mode Ctrl+W to `:qa!`. Never assume default Vim navigation or Insert-mode keys. Inspect effective mappings in the target buffer and use explicit RPC window selection for navigation. A remote UI controls the existing editor, including its quit commands.

Verify plugin behavior against running Neovim instances over the `$NVIM` socket:

```bash
# Reload module in running instance and execute test command
nvim --server "$NVIM" --remote-expr 'execute("lua package.loaded[\"myplugin\"]=nil; require(\"myplugin\")")'
nvim --server "$NVIM" --remote-expr 'execute("MyCommand")'
```

---

## Reference Map

| Reference File | Purpose |
| --- | --- |
| [references/architecture.md](references/architecture.md) | Module stratification, dependency layers, require patterns, and circular dependency resolution. |
| [references/configuration.md](references/configuration.md) | Configuration schemas, keymap tables, command integration, and lazy.nvim specifications. |
| [references/rendering-and-highlights.md](references/rendering-and-highlights.md) | Viewport decoration providers, large buffer rendering, syntax highlighting, and folding mechanics. |
| [references/async-and-git.md](references/async-and-git.md) | Asynchronous Git/CLI execution, diff parsing, hunk staging, and Tree-sitter integration. |
| [references/trouble-and-snacks.md](references/trouble-and-snacks.md) | Trouble.nvim v3 custom sources and Snacks.nvim diff rendering integration. |
| [references/common-bugs.md](references/common-bugs.md) | Defect catalog covering fold collapse, cursor jump regressions, modal cursor leakage, and partial buffer rendering. |
| [references/live-nvim-rpc.md](references/live-nvim-rpc.md) | `$NVIM` socket communication, RPC expressions, state queries, and safety rules. |

Use the **`tui-test`** skill when driving terminal interactions or validating cursor positions, screen text, or cell styles.
