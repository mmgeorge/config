local api = vim.api
local mappings = require("keyhelp.mappings")
local window = require("keyhelp.window")
local M = {}
local rows = mappings.layouts.qwerty
local dock = "bottom"
local labels = {}
local delay = 200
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

-- The trigger is removed during the query, so replay uses the original mappings
-- (including lazy-loaded commands, expression mappings and native fallbacks).
local function install(buf, mode, lhs)
  if not api.nvim_buf_is_loaded(buf) or vim.bo[buf].filetype == "Keyhelp" then return end
  local existing = api.nvim_buf_call(buf, function() return vim.fn.maparg(lhs, mode, false, true) end)
  if existing.buffer == 1 then return end
  local function query()
    vim.keymap.del(mode, lhs, { buffer = buf })
    local seq = vim.keycode(lhs)
    local count = vim.v.count > 0 and tostring(vim.v.count) or ""
    local opts = context(mode)
    opts.auto = true
    local leader = lhs == "<Leader>"
    opts.layer = leader and 2 or 1
    local preview, pending
    local function show()
      window.close(preview)
      opts.path = leader and seq:sub(#vim.keycode(lhs)+1) or seq
      preview = window.open(opts)
      vim.cmd.redraw()
    end
    local ok, err = pcall(function()
      while next(mappings.children(opts.maps, seq)) do
        local exact = opts.maps[seq]
        if exact and exact.local_map and exact.nowait then break end
        if preview then show() else
          pending = vim.defer_fn(show, delay)
        end
        local key = vim.fn.getcharstr()
        if pending and not pending:is_closing() then pending:close() end
        if key == vim.keycode("<Esc>") then seq = "" break end
        if key == "\r" and exact then break end
        if key == vim.keycode("<F2>") and not opts.maps[seq .. key] then
          opts.shift = not opts.shift
          if not preview then show() end
        else
          seq = seq .. key
        end
      end
    end)
    if pending and not pending:is_closing() then pending:close() end
    window.close(preview)
    if ok and seq ~= "" and api.nvim_get_current_buf() == buf then api.nvim_feedkeys(count .. seq, "mi", false) end
    vim.schedule(function() install(buf, mode, lhs) end)
    if not ok and not tostring(err):match("Interrupt") then error(err) end
  end
  vim.keymap.set(mode, lhs, mappings.trigger(query), { buffer = buf, nowait = true, silent = true, desc = "Show prefix keys" })
end

function M.setup(opts)
  opts = opts or {}
  dock = opts.dock or "bottom"
  assert(dock == "bottom" or dock == "bottom-right", "Keyhelp dock must be bottom or bottom-right")
  rows = mappings.layout(opts.layout or "qwerty")
  labels = opts.labels or {}
  delay = opts.delay or 200
  vim.keymap.set("n", "?", M.open, { desc = "Keyhelp", silent = true })
  local group = api.nvim_create_augroup("Keyhelp", { clear = true })
  local function attach(buf)
    if not api.nvim_buf_is_valid(buf) or vim.bo[buf].buftype == "terminal" then return end
    for mode, triggers in pairs(mappings.triggers) do
      for _, lhs in ipairs(triggers) do install(buf, mode, lhs) end
    end
  end
  api.nvim_create_autocmd("BufEnter", { group = group, callback = function(event)
    vim.schedule(function() attach(event.buf) end)
  end })
  attach(api.nvim_get_current_buf())
end

return M
