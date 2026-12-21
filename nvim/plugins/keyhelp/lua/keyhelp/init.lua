local api = vim.api
local mappings = require("keyhelp.mappings")
local window = require("keyhelp.window")
local M = {}
local rows = mappings.layouts.qwerty
local dock = "bottom"
local labels = {}
local automatic = require("keyhelp.automatic")
local active

local function context(mode)
  local buf = api.nvim_get_current_buf()
  return { rows = rows, source = api.nvim_get_current_win(), maps = mappings.collect(buf, mode, labels),
    mode = mode, source_buf = buf, labels = labels, dock = dock }
end

function M.open()
  window.close(active)
  active = window.open(context("n"))
  return active and active.win
end

function M.setup(opts)
  opts = opts or {}
  dock = opts.dock or "bottom"
  assert(dock == "bottom" or dock == "bottom-right", "Keyhelp dock must be bottom or bottom-right")
  rows = mappings.layout(opts.layout or "qwerty")
  labels = opts.labels or {}
  vim.keymap.set("n", "?", M.open, { desc = "Keyhelp", silent = true })
  automatic.setup(opts.auto or {}, context)
end

return M
