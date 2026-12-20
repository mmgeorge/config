return {
  {
    "keyhelp-local",
    dir = vim.fs.dirname(vim.fs.dirname(vim.fs.dirname(debug.getinfo(1, "S").source:sub(2)))),
    main = "keyhelp",
    -- Install prefix triggers after the editor's own mappings are defined.
    event = "VimEnter",
    opts = { layout = "apt3", delay = 200 },
  },
}
