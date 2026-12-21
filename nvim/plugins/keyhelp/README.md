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
| Left / Right | Cycle Base, Leader, Local, Ctrl, Meta and Spc |
| Space | Jump to Leader |
| F2 | Toggle shifted keys on the keyboard layers |
| Letter or punctuation | Follow a chord marked with `›` |
| Backspace | Go back one prefix |
| Page Down / Page Up | Cycle pages in Spc |
| Escape | Go back one prefix or close at the top level |
| `?` | Close from any level |

Local appears only when LocalLeader differs from Leader and the current
mode has LocalLeader shortcuts. When both leaders use the same key,
Leader shows both sets of shortcuts. A buffer-local shortcut hides the
global shortcut with the same sequence in both the browser and preview.

Spc appears only for shortcuts that use keys outside the keyboard layout, including
parentheses, function keys and modified keys such as `C-_`. It shows the full
sequence for chords. Press Left from Base to go directly to Spc.
Changing modes in Keyhelp keeps the current layer and leaves the source
buffer’s editing mode unchanged.

Pause partway through a mapped chord in Normal or Visual mode for 500 ms
to see the next keys. Each key restarts the delay until the preview opens.
The preview then updates immediately and leaves focus in the source window.
Continue typing to run the command, press Backspace to go up one level,
or press Escape to cancel.

Keyhelp discovers prefixes from multi-key mappings at setup, on buffer
entry, when the filetype changes and when an LSP client attaches. It leaves
existing buffer-local actions on the first key untouched. Neovim handles
chords starting with Ctrl-C directly because Ctrl-C interrupts the preview's input reader. Set
`auto.enabled = false` to keep only the manual browser, or list first keys
in `auto.exclude` to skip specific prefixes.

The [local lazy.nvim spec](../../lua/plugins/keyhelp.lua) selects `apt3` with the Angle modification.
Other built-ins are `qwerty`, `colemak`, and `dvorak`. For a custom layout,
set `opts.layout` to three strings of ten distinct keys in physical QWERTY order.
This changes the display order only.

```lua
opts = {
  dock = "bottom",
  layout = { "wgdfbqluoy", "rsthkjneai", "cmpvxz;,./" },
  auto = { enabled = true, delay = 500, modes = { "n", "x" }, exclude = {} },
},
```
