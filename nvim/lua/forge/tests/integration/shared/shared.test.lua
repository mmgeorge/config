local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local temp = dofile("nvim/lua/forge/tests/support/temp.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local equal = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function open_suggestion_source(lines)
  local workspace = temp.directory("suggestion")
  local path = vim.fs.joinpath(workspace, "source.lua")
  assert(vim.fn.writefile(lines, path) == 0)
  vim.cmd.edit(vim.fn.fnameescape(path))
  local edit = {
    path = "source.lua", first_line = 1, original = { "local value = 1", "return value" },
    start_line = 1, end_line = 1, replacement = { "local value = 2" },
  }
  return workspace, vim.api.nvim_get_current_buf(), edit
end

T["confirmed suggestion relocates the captured span and is undoable"] = function()
  local original = { "-- inserted since capture", "local value = 1", "return value" }
  local workspace, source, edit = open_suggestion_source(original)
  local suggestion = require("forge.shared.suggestion")

  suggestion.confirm_apply(workspace, edit)
  equal(vim.bo.filetype, "ForgeConfirm")
  keymap.invoke("n")
  equal(buffer.lines(source), original)

  suggestion.confirm_apply(workspace, edit)
  keymap.invoke("y")
  equal(vim.api.nvim_get_current_buf(), source)
  equal(buffer.lines(source), { "-- inserted since capture", "local value = 2", "return value" })
  vim.cmd.undo()
  equal(buffer.lines(source), original)
end

T["suggestion confirmation refuses edits made while the popup is open"] = function()
  local workspace, source, edit = open_suggestion_source({ "local value = 1", "return value" })
  local alerts = notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  require("forge.shared.suggestion").confirm_apply(workspace, edit)
  vim.api.nvim_buf_set_lines(source, 0, 1, false, { "local value = 3" })

  keymap.invoke("y")
  equal(vim.api.nvim_get_current_buf(), source)
  equal(buffer.lines(source), { "local value = 3", "return value" })
  equal(alerts:messages(), { "The selected lines changed in source.lua" })
end

return T
