local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local eq = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function preview()
  for _, win in ipairs(vim.api.nvim_list_wins()) do
    local buf = vim.api.nvim_win_get_buf(win)
    if vim.bo[buf].filetype == "Keyhelp" then return buf end
  end
end

T["pausing on a discovered chord shows the local winner and Backspace revisits its parent"] = function()
  vim.cmd.enew()
  local result = {}
  vim.keymap.set("n", "fx", function() error("shadowed") end, { desc = "Global" })
  vim.keymap.set("n", "fx", function() result[#result+1] = "local" end, { buffer = true, desc = "Local" })
  vim.keymap.set("n", "frs", function() end, { buffer = true, desc = "Nested" })
  require("keyhelp").setup({ auto = { delay = 5 } })
  local input = { "r", vim.keycode("<BS>"), "x" }
  vim.fn.getcharstr = function()
    if #input == 3 then
      eq(preview(), nil)
      assert(vim.wait(500, function() return preview() ~= nil end))
    end
    local buf = assert(preview())
    assert(buffer.find_row(buf, #input == 2 and "Nested" or "Local"))
    eq(buffer.find_row(buf, "Global"), nil)
    return table.remove(input, 1)
  end
  keymap.invoke("f")
  keymap.feed("")
  eq(result, { "local" })
  eq(preview(), nil)
end

T["a shared leader previews both scopes and Escape cancels"] = function()
  vim.cmd.enew()
  vim.g.mapleader, vim.g.maplocalleader = " ", " "
  local function unexpected() error("cancelled chord ran") end
  vim.keymap.set("n", "<Leader>w", unexpected, { desc = "Water fern" })
  vim.keymap.set("n", "<Leader>r", unexpected, { desc = "Remove fern" })
  vim.keymap.set("n", "<LocalLeader>r", unexpected, { buffer = true, desc = "Repot fern" })
  require("keyhelp").setup({ auto = { delay = 0 } })
  vim.fn.getcharstr = function()
    local buf = assert(preview())
    assert(buffer.find_row(buf, "Water fern"))
    assert(buffer.find_row(buf, "Repot fern"))
    eq(buffer.find_row(buf, "Remove fern"), nil)
    return vim.keycode("<Esc>")
  end
  keymap.invoke("<Space>")
  eq(preview(), nil)
end

T["ambiguous global actions still execute alone and as counted chords"] = function()
  vim.cmd.enew()
  local calls = {}
  vim.keymap.set("n", "f", function() calls[#calls+1] = "single" end, { desc = "Single" })
  vim.keymap.set("n", "fx", function() calls[#calls+1] = vim.v.count end, { desc = "Pair" })
  vim.o.timeoutlen = 30
  require("keyhelp").setup({ auto = { delay = 5 } })
  eq(require("keyhelp.mappings").collect(0, "n").f.desc, "Single")
  keymap.invoke("f")
  keymap.feed("")
  isolation.drain_scheduled_work()
  keymap.feed("3fx")
  eq(calls, { "single", 3 })
  eq(preview(), nil)
end

T["a repeated interrupt key completes a buffer-local chord"] = function()
  vim.cmd.enew()
  local calls = 0
  vim.keymap.set("n", "<C-c><C-c>", function() calls = calls + 1 end, { buffer = true, desc = "Clear canvas" })
  require("keyhelp").setup()
  eq(keymap.find("<C-c>", { buffer = vim.api.nvim_get_current_buf() }), nil)
  keymap.feed("<C-c><C-c>")
  eq(calls, 1)
end

T["refresh respects exclusions, mode limits and local actions"] = function()
  vim.cmd.enew()
  local help = require("keyhelp")
  local function action() end
  vim.keymap.set("n", "f", action, { buffer = true, nowait = true })
  vim.keymap.set("n", "fa", action)
  vim.keymap.set("n", "ra", action)
  vim.keymap.set("x", "sa", action)
  help.setup({ auto = { modes = { "n" }, exclude = { "r" } } })
  eq(keymap.get("f").callback == action, true)
  eq(keymap.find("r"), nil)
  eq(keymap.find("s", { mode = "x" }), nil)
  vim.keymap.set("n", "sa", action, { buffer = true })
  vim.api.nvim_exec_autocmds("LspAttach", { buffer = 0 })
  isolation.drain_scheduled_work()
  eq(keymap.get("s").desc, "Show prefix keys")
  help.setup({ auto = { enabled = false } })
  eq(keymap.find("s"), nil)
  eq(keymap.get("f").callback == action, true)
end

return T
