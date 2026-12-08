# Keep the Clear Action spell picker working on Neovim nightly

## Problem

In a Forge PR review, place the cursor on a Harper-flagged word in an editable comment and press `<Space>r` on the APT3 layout. The shortcut should open the `clear-action.nvim` popup with spelling corrections and **Add "word" to the global dictionary**. On Neovim 0.13 nightly (`v0.13.0-dev-2250+g55fe5f0617`), it instead reports `E5108: position_encoding: expected string, got nil` before the popup opens.

## Cause and current state

[Clear Action calls `vim.lsp.util.make_range_params()` without an encoding](https://github.com/luckasRanarison/clear-action.nvim/blob/2854c3fda5720c7e53b5a9537774fae212224484/lua/clear-action/actions.lua#L87). Neovim 0.12 warned and fell back to the first attached client's encoding. [Neovim nightly removed that fallback](https://github.com/neovim/neovim/commit/9e5982f0716b889b0be8ce7ef4d9230771bfd6e7). The error occurs while building the LSP request, not while rendering the picker or applying a Harper action. The plugin's Visual and explicit-range branches also omit the encoding.

Commit `14077efe` temporarily replaced Clear Action with `vim.lsp.buf.code_action()`. The shortcut did not change, but the built-in action picker calls `vim.ui.select`, which Snacks already provides. That change was undone to restore the [original Clear Action configuration](../nvim/lua/plugins/code_actions.lua) and its own popup, leaving the nightly bug in place. No matching report or fix was found in the plugin's upstream tracker. [luckasRanarison/clear-action.nvim#36](https://github.com/luckasRanarison/clear-action.nvim/pull/36) is unrelated and only applies when the plugin's popup is disabled.

## Fix direction

Keep the existing shortcut and popup. Fix range construction in Clear Action using each receiving LSP client's negotiated position encoding rather than hard-coding one encoding or borrowing it from the first client. Cover Normal mode, Visual mode, and explicit ranges. Verify on nightly that the popup opens for a flagged word after a non-ASCII character and that choosing the dictionary action adds the intended word.
