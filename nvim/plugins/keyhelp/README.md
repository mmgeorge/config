# Keyhelp

Press `?` in Normal mode to open Keyhelp along the bottom edge. This global
mapping replaces backward search. Insert mode still accepts a literal question
mark. Keyhelp reads the active buffer's mappings and shows local actions in
preference to global ones. Other plugins can bind their own buffer-local `?`.

Set `opts.dock` to choose the position and arrangement for both Keyhelp and chord previews.

- `"bottom"` (default) spans the editor. The three columns show the top, home and bottom keyboard rows. The left hand appears above the divider and the right hand below it.
- `"bottom-right"` uses a compact 40-cell panel. Its two columns show the left and right hands, with a section for each keyboard row.

Dim keys have no mapping on this layer. A `›` at the right edge marks the start of a
chord. Press that key in Keyhelp to see the next keys.

| Key | In Keyhelp |
| --- | --- |
| Tab | Browse Normal, Insert, Visual and Operator-pending mappings |
| Left / Right | Cycle Base, Leader, Ctrl, Meta and Spc |
| Space | Jump to Leader |
| F2 | Toggle shifted keys on the keyboard layers |
| Letter or punctuation | Follow a chord marked with `›` |
| Backspace | Go back one prefix |
| Page Down / Page Up | Cycle pages in Spc |
| Escape or `?` | Close |

Spc lists shortcuts that use keys outside the keyboard layout, including
parentheses, function keys and modified keys such as `C-_`. It shows the full
sequence for chords. Press Left from Base to go directly to Spc.
Changing modes in Keyhelp keeps the current layer and leaves the source
buffer’s editing mode unchanged.

Pause after Leader in Normal or Visual mode, or `o` in Normal mode, to see
the next keys after 200 ms. The preview leaves focus in the source window.
Continue typing to run the command or press Escape to cancel. An existing
buffer-local mapping on the trigger itself takes priority.

The [local lazy.nvim spec](../../lua/plugins/keyhelp.lua) selects `apt3` with the Angle modification.
Other built-ins are `qwerty`, `colemak`, and `dvorak`. For a custom layout,
set `opts.layout` to three strings of ten distinct keys in physical QWERTY order.
This changes the display order only.

```lua
opts = {
  dock = "bottom",
  layout = { "wgdfbqluoy", "rsthkjneai", "cmpvxz;,./" },
  delay = 200,
},
```
