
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
vim.opt.rtp:prepend(config_root)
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
      paths = { config_root },
    },
  },
  change_detection = {
    notify = false
  }
})

require("vim_options")
require("keymap");
require("keyhelp").setup({ layout = "apt3" })
require("diagnostics");
require("autosnippets");
require("session_log").setup()
