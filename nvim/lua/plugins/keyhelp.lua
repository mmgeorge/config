local config_root = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h:h")

return {
  {
    "keyhelp-local",
    dir = vim.fs.joinpath(config_root, "plugins", "keyhelp"),
    main = "keyhelp",
    -- Install prefix triggers after the editor's own mappings are defined.
    event = "VimEnter",
    opts = { layout = "apt3", delay = 200 },
  },
}
