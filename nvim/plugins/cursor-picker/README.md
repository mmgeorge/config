# Cursor Picker

Cursor Picker displays Neovim code actions near the cursor. Other selections
go to the editor's original selector.

The [editor configuration](../../init.lua) calls `require("cursor_picker").setup()`
before lazy.nvim starts so the plugin captures that selector. The
[implementation](lua/cursor_picker/init.lua) uses Forge's popup and rendering
modules. Both plugin directories need to be on the runtime path.
