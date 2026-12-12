local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })
local eq = MiniTest.expect.equality

---Create a disposable workspace holding one file, removed after the case.
---@param name string
---@param lines string[]
---@return string workspace
---@return string path
local function workspace_with_file(name, lines)
  local root = vim.fn.tempname()
  vim.fn.mkdir(vim.fs.joinpath(root, "dir"), "p")
  local path = vim.fs.joinpath(root, name)
  vim.fn.writefile(lines, path)
  MiniTest.finally(function() pcall(vim.fn.delete, root, "rf") end)
  return root, path
end

---Load a file as a loaded buffer and make it current.
---@param path string
---@return integer buffer
local function open_file(path)
  vim.cmd("edit " .. vim.fn.fnameescape(path))
  return vim.api.nvim_get_current_buf()
end

T["source_fence_formats_workspace_lines"] = function()
  local suggestion = require("forge.shared.suggestion")
  local root = vim.fn.tempname()
  local fence = suggestion.source_fence({ workspace = root, path = vim.fs.joinpath(root, "dir", "a b.lua"),
    first_line = 10, lines = { "local a = 1", "print(a)", "return a" } })
  eq(fence, { "```lua dir/a%20b.lua#L10-L12", "local a = 1", "print(a)", "return a", "```" })
  local tricky = suggestion.source_fence({ workspace = root, path = vim.fs.joinpath(root, "dir", "a b.lua"),
    first_line = 10, lines = { "```" } })
  eq(tricky, { "````lua dir/a%20b.lua#L10-L10", "```", "````" })
end

T["source_fence_refuses_unsupported_paths"] = function()
  local suggestion = require("forge.shared.suggestion")
  local root = vim.fn.tempname()
  eq(suggestion.source_fence({ workspace = root, path = vim.fs.joinpath(vim.fn.tempname(), "a.lua"),
    first_line = 1, lines = { "x" } }), nil)
  eq(suggestion.source_fence({ workspace = root, path = vim.fs.joinpath(root, "dir", "a#b.lua"),
    first_line = 1, lines = { "x" } }), nil)
end

T["apply_replaces_span_as_one_undo_step"] = function()
  local suggestion = require("forge.shared.suggestion")
  local root, path = workspace_with_file("a.lua", { "one", "two", "three" })
  local buffer = open_file(path)
  local edit = { path = "a.lua", first_line = 1, original = { "one", "two", "three" },
    start_line = 2, end_line = 2, replacement = { "TWO" } }
  eq({ suggestion.apply(root, edit) }, { true })
  eq(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), { "one", "TWO", "three" })
  eq(vim.bo[buffer].modified, true)
  vim.cmd("undo")
  eq(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), { "one", "two", "three" })
end

T["apply_relocates_unique_shift_and_refuses_ambiguity"] = function()
  local suggestion = require("forge.shared.suggestion")
  local root, path = workspace_with_file("a.lua", { "one", "two", "three" })
  local buffer = open_file(path)
  vim.api.nvim_buf_set_lines(buffer, 0, 0, false, { "zero", "zero2" })
  local edit = { path = "a.lua", first_line = 1, original = { "one", "two", "three" },
    start_line = 2, end_line = 2, replacement = { "TWO" } }
  eq({ suggestion.apply(root, edit) }, { true })
  eq(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), { "zero", "zero2", "one", "TWO", "three" })

  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { "one", "two", "three", "pad", "one", "two", "three" })
  local ambiguous = { path = "a.lua", first_line = 9, original = { "one", "two", "three" },
    start_line = 10, end_line = 10, replacement = { "TWO" } }
  local applied, reason = suggestion.apply(root, ambiguous)
  eq(applied, false)
  eq(reason, "The selected lines appear more than once in a.lua")
  eq(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), { "one", "two", "three", "pad", "one", "two", "three" })
end

T["apply_refuses_changed_or_readonly_buffers"] = function()
  local suggestion = require("forge.shared.suggestion")
  local root, path = workspace_with_file("a.lua", { "one", "two", "three" })
  local buffer = open_file(path)
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { "one", "CHANGED", "three" })
  local edit = { path = "a.lua", first_line = 1, original = { "one", "two", "three" },
    start_line = 2, end_line = 2, replacement = { "TWO" } }
  local applied, reason = suggestion.apply(root, edit)
  eq(applied, false)
  eq(reason, "The selected lines changed in a.lua")
  eq(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), { "one", "CHANGED", "three" })

  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { "one", "two", "three" })
  vim.bo[buffer].modifiable = false
  applied, reason = suggestion.apply(root, edit)
  eq(applied, false)
  eq(reason, "a.lua is read-only")
  eq(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), { "one", "two", "three" })
end

T["confirm_apply_applies_only_on_yes"] = function()
  local suggestion = require("forge.shared.suggestion")
  local popup = { prompt = nil, on_yes = nil }
  stub(require("forge.infra.confirm"), "open", function(lines, on_yes)
    popup.prompt, popup.on_yes = lines, on_yes
    return 0
  end)
  local applied = {}
  stub(suggestion, "apply", function(workspace, edit)
    applied[#applied + 1] = { workspace, edit }
    return true
  end)
  local edit = { path = "a.lua", first_line = 1, original = { "one" }, start_line = 1, end_line = 1,
    replacement = { "ONE" } }
  suggestion.confirm_apply("/repo", edit)
  eq(popup.prompt[1], "Replace code?")
  eq(#applied, 0)
  popup.on_yes()
  eq(applied, { { "/repo", edit } })
end

return T
