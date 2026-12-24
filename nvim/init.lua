
-- To load, modify .config/nvim/init.lua to point here, e.g, assuming we're at ~/config, then
-- dofile(vim.fn.expand("$HOME/config/nvim/init.lua"))

vim.deprecate = function() end

vim.g.mapleader=" "
vim.g.maplocalleader=" "
vim.g.loaded_matchit = 1

local lazypath = vim.fn.stdpath("data") .. "/lazy/lazy.nvim"
if not (vim.uv or vim.loop).fs_stat(lazypath) then
  vim.fn.system({
    "git",
    "clone",
    "--filter=blob:none",
    "https://github.com/folke/lazy.nvim.git",
    "--branch=stable", -- latest stable release
    lazypath,
  })
end

local config_root = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h")
-- Cursor Picker and Forge capture editor state before lazy.nvim starts.
local runtime_roots = { config_root }
for _, plugin in ipairs({ "cursor-picker", "forge", "keyhelp" }) do
  table.insert(runtime_roots, vim.fs.joinpath(config_root, "plugins", plugin))
end
vim.opt.rtp:prepend(runtime_roots)
vim.opt.rtp:prepend(lazypath)

-- Capture Neovim's built-in selector before plugins load.
require("cursor_picker").setup()

-- Capture the launch directory before plugins can change the working directory.
require("forge.views.harness.suggestions.file_paths")

require("lazy").setup("plugins", {
  performance = {
    rtp = {
      paths = runtime_roots,
    },
  },
  change_detection = {
    notify = false
  }
})

require("github_commands").setup()
require("vim_options")
require("keymap");
require("diagnostics");
require("autosnippets");
require("session_log").setup()
