# Refresh Keyhelp’s built-in command catalog

Update `nvim/plugins/keyhelp/lua/keyhelp/builtins.lua` using the installed Neovim help index.

1. Run the saved Harness check `extract-nvim-builtins` with the `all` selector. Read stdout with `check_detail` and follow every cursor to collect the full Lua module. Review any removals on stderr against the installed Neovim version.
2. Compare the generated module with the existing catalog. Preserve the generated mode groups, command keys, order, and escaping. Keep existing names and descriptions unless they are inaccurate.
3. Replace every `<TODO>` with a short Title Case name. Aim for 20 display cells or fewer. Use familiar VS Code terms for general editing and Helix terms for modal actions when they match Neovim’s behavior. Prefer **Copy** for yank and distinguish **Paste Before** from **Paste After**.
4. Check ambiguous descriptions and aliases against Neovim help. Name equivalent commands consistently. Preserve meaningful distinctions such as Word and WORD. For example, `r` means **Replace Character** in Normal mode and **Replace Selection** in Visual mode. Keep each `desc` accurate and nonempty for future use. The popup displays only `name`.
5. Save the updated module. Run the extractor again and compare stdout with the saved file. Resolve unexpected differences, missing fields, and leftover placeholders. Run `lua-test` for `nvim/plugins/keyhelp/tests/unit/init.test.lua` and report additions, removals, and any unresolved naming decisions.

Include only commands that Neovim indexes. Native multi-key commands such as `gg` and `gk` belong in the catalog. Leave custom sequences such as `ggVG`, composed operations such as `diw`, plugin actions, and physical keyboard layouts out of it.
