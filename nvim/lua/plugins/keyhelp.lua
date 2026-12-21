local config_root = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h:h")

local labels = {
  ["Expand Selection"] = "Expand",
  ["Shrink Selection"] = "Shrink",
  ["End of Subword"] = "Subword End",
  ["Previous Subword"] = "Subword Prev",
  ["Blank Line Above"] = "Blank Above",
  ["Blank Line Below"] = "Blank Below",
  ["Move Selection Down"] = "Move Down",
  ["Move Selection Up"] = "Move Up",
  ["Copy Selection"] = "Copy",
  ["Toggle Split or Join"] = "Split/Join",
  ["Toggle syntax join or go to final native document row"] = "Split/Join or End",
  ["Wrap in ' '"] = "Wrap ''",
  ["Wrap in \" \""] = "Wrap \"\"",
  ["Wrap in Parentheses"] = "Wrap ()",
  ["Wrap in < >"] = "Wrap <>",
  ["Wrap in Brackets"] = "Wrap []",
  ["Wrap in Braces"] = "Wrap {}",
  ["Copy to Clipboard"] = "System Copy",
  ["Copy Lines"] = "System Copy Lines",
  ["Paste from Clipboard"] = "System Paste",
  ["Rename Symbol"] = "Symbol Rename",
  ["Find Symbols"] = "Symbol Find",
  ["Go to Definition"] = "Symbol Definition",
  ["Lsp references"] = "Symbol References",
  ["Show Hover"] = "Symbol Hover",
  ["Previous tab"] = "Tab Prev",
  ["Next tab"] = "Tab Next",
  ["New tab"] = "Tab New",
  ["Close current tab"] = "Tab Close",
  ["Move current tab left"] = "Tab Move Left",
  ["Move current tab right"] = "Tab Move Right",
  ["Split Window"] = "Window Split",
  ["Previous Window"] = "Window Prev",
  ["Close Other Windows"] = "Window Close Others",
  ["Force Close Window"] = "Window Force Close",
  ["Delete Buffer"] = "Buffer Delete",
  ["Toggle Quickfix"] = "Quickfix",
  ["Toggle Errors"] = "Errors",
  ["Toggle Diagnostics"] = "Diagnostics",
  ["Show Diagnostics"] = "Diagnostics Here",
  ["Next Error"] = "Error Next",
  ["Reindent Lines"] = "Line Reindent",
  ["Split Line"] = "Line Split",
  ["Toggle Line Comment"] = "Comment",
  ["Quit Without Saving"] = "Quit Unsaved",
  ["Save File"] = "Save",
  ["Toggle Breakpoint"] = "Breakpoint",
  ["Set breakpoint"] = "Breakpoint",
  ["Continue Debugging"] = "Debug Continue",
  ["Run Debug"] = "Debug Run",
  ["Browse Scopes"] = "Debug Scopes",
  ["Browse Threads"] = "Debug Threads",
  ["Browse Frames"] = "Debug Frames",
  ["Browse Expressions"] = "Debug Expressions",
  ["Browse breakpoints"] = "Breakpoints",
  ["Run nearest test"] = "Test Nearest",
  ["Run test file"] = "Test File",
  ["Toggle test summary"] = "Test Summary",
  ["Open test output"] = "Test Output",
  ["Pick Task"] = "Task Pick",
  ["Open Last Task"] = "Task Last",
  ["Open Tasks"] = "Tasks",
  ["Search and replace"] = "Find/Replace",
  ["? rip substitute"] = "Substitute",
  ["Oil file browser"] = "File Browser",
  ["Search lines"] = "Line Search",
  ["Document (Neogen)"] = "Generate Docs",
  ["Flash Treesitter"] = "Flash Syntax",
  ["Quote selected editor text in the active Harness prompt"] = "Harness Quote",
  ["Open Forge Status"] = "Forge Status",
  ["Create a fresh Harness session"] = "Harness New",
  ["Open an existing worktree in WezTerm"] = "Worktree Open",
}

for _, action in ipairs({ "Select", "Copy", "Delete", "Change" }) do
  labels[action .. " Inner Word"] = "Word " .. action
  labels[action .. " to Match"] = "Match " .. action
  for _, pair in ipairs({ "()", "{}", "[]", "<>", "''", '""' }) do
    labels[action .. " Inside " .. pair] = pair .. " " .. action .. " Inside"
    labels[action .. " Around " .. pair] = pair .. " " .. action .. " Around"
  end
end

return {
  {
    "keyhelp-local",
    dir = vim.fs.joinpath(config_root, "plugins", "keyhelp"),
    main = "keyhelp",
    -- Install prefix triggers after the editor's own mappings are defined.
    event = "VimEnter",
    opts = {
      layout = "apt3", dock = "bottom", labels = labels,
      auto = { enabled = true, delay = 500, modes = { "n", "x" }, exclude = {} },
    },
  },
}
