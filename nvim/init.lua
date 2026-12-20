
-- To load, modify .config/nvim/init.lua to point here, e.g, assuming we're at ~/config, then
-- dofile(vim.fn.expand("$HOME/config/nvim/init.lua"))

vim.deprecate = function() end


-- Silence the specific position encoding message
-- local notify_original = vim.notify
-- vim.notify = function(msg, ...)
--   if
--     msg
--     and (
--       msg:match 'position_encoding param is required'
--       or msg:match 'Defaulting to position encoding of the first client'
--       or msg:match 'multiple different client offset_encodings'
--     )
--   then
--     return
--   end
--   return notify_original(msg, ...)
-- end

vim.g.mapleader=" "
vim.g.maplocalleader=" "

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
if not vim.g.vscode then require("cursor_picker").setup() end

-- Capture the launch directory before plugins can change the working directory.
require("forge.views.harness.completion.file_source")

require("lazy").setup("plugins", {
  defaults = {
    cond = not vim.g.vscode,
  },
  performance = {
    rtp = {
      paths = runtime_roots,
    },
  },
  change_detection = {
    notify = false
  }
})

require("vim_options")
require("keymap");
require("diagnostics");
require("autosnippets");
require("session_log").setup()
