# Refresh Keyhelp’s built-in command catalog

Refresh the two Lua files in `nvim/plugins/keyhelp/codegen/`. Keyhelp loads only `builtins.lua`.

1. Run the saved Harness check `extract-nvim-builtins` with the `all` selector. Read stdout with `check_detail`, following every cursor. Save the complete output as `extracted.lua`, leaving its `<TODO>` placeholders intact.
2. Compare `extracted.lua` with `builtins.lua` by mode and command. Apply additions and confirmed removals to `builtins.lua`. Preserve existing curated names and descriptions unless inaccurate. Review changed descriptions against Neovim help.
3. In `builtins.lua`, replace every `<TODO>` with a short Title Case name. Aim for 12 display cells and keep names within 20. Lead related actions with the same noun, as in **Window Prev**, **Window Close Others**, and **Symbol Rename**. Use familiar VS Code terms for general editing and Helix terms for modal actions when they match Neovim’s behavior. Prefer **Copy** for yank and distinguish **Paste Before** from **Paste After**.
4. Check ambiguous descriptions and aliases against Neovim help. Name equivalent commands consistently. Preserve meaningful distinctions such as Word and WORD. For example, `r` means **Replace Char** in Normal mode and **Replace** in Visual mode. Keep each `desc` accurate and nonempty for future use. The popup displays only `name`.
5. Verify both files have identical mode and command keys. Check `builtins.lua` for empty fields and remaining placeholders. Run `lua-test` for `nvim/plugins/keyhelp/tests/unit/init.test.lua` and report additions, removals, and unresolved naming decisions.

Include only commands that Neovim indexes. Native multi-key commands such as `gg` and `gk` belong in the catalog. Leave custom sequences such as `ggVG`, composed operations such as `diw`, plugin actions, and physical keyboard layouts out of it.
