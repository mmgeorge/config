local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })
local eq = MiniTest.expect.equality

T["ranged_command_sends_linked_fence"] = function()
  local editor_prompt = require("forge.views.harness.editor_prompt")
  local session = require("forge.session")
  local activity = require("forge.views.harness.activity")
  local input_state = require("forge.views.harness.input_state")
  local prompt_submission = require("forge.views.harness.prompt_submission")
  local root = vim.fn.tempname()
  vim.fn.mkdir(vim.fs.joinpath(root, "dir"), "p")
  local path = vim.fs.joinpath(root, "dir", "a.lua")
  vim.fn.writefile({ "alpha", "beta", "gamma" }, path)
  MiniTest.finally(function() pcall(vim.fn.delete, root, "rf") end)
  vim.cmd("edit " .. vim.fn.fnameescape(path))
  session.harness_by_id.dest = { session = { id = "dest", workspace = root } }
  stub(session, "active_session_id", function() return "dest" end)
  stub(activity, "unavailable_reason", function() return nil end)
  stub(input_state, "is_current", function() return true end)
  local sent
  stub(prompt_submission, "start", function(_, draft, done)
    sent = draft
    done(nil, nil)
  end)
  editor_prompt.open("ask", { args = "What does this do?", range = 1, line1 = 2, line2 = 3 })
  local expected = "```lua dir/a.lua#L2-L3\nbeta\ngamma\n```"
  eq(sent ~= nil, true)
  eq(sent.text:sub(-#expected), expected)
  eq(sent.text:find("    beta", 1, true), nil)
end

---Run `prefill` against a file inside a workspace and return the composer calls it made.
local function run_prefill(mode)
  local editor_prompt = require("forge.views.harness.editor_prompt")
  local session = require("forge.session")
  local composer_draft = require("forge.views.harness.composer_draft")
  local root = vim.fn.tempname()
  vim.fn.mkdir(root, "p")
  local path = vim.fs.joinpath(root, "a.lua")
  vim.fn.writefile({ "alpha", "beta", "gamma" }, path)
  MiniTest.finally(function() pcall(vim.fn.delete, root, "rf") end)
  vim.cmd("edit " .. vim.fn.fnameescape(path))
  local composer = vim.api.nvim_create_buf(false, true)
  local window = vim.api.nvim_open_win(composer, false,
    { relative = "editor", row = 0, col = 0, width = 20, height = 3 })
  MiniTest.finally(function() pcall(vim.api.nvim_win_close, window, true) end)
  stub(vim.fn, "mode", function() return mode end)
  stub(vim.fn, "getpos", function() return { 0, 2, 1, 0 } end)
  stub(vim.fn, "getregionpos", function() return { { { 0, 2, 1, 0 }, { 0, 2, 5, 0 } }, { { 0, 3, 1, 0 }, { 0, 3, 5, 0 } } } end)
  stub(vim.fn, "getregion", function() return { "beta", "gamma" } end)
  stub(session, "active_session_id", function() return "dest" end)
  stub(require("forge.views.harness"), "open_active", function(callback)
    callback({ session = { id = "dest", workspace = root }, composer_buf = composer, composer_win = window })
  end)
  local calls = {}
  stub(composer_draft, "append_block", function(_, _, fence) calls[#calls + 1] = { "block", fence } end)
  stub(composer_draft, "append_quote", function(_, _, lines) calls[#calls + 1] = { "quote", lines } end)
  editor_prompt.prefill()
  return calls
end

T["prefill_appends_linked_fence_for_linewise_selection"] = function()
  local linewise = run_prefill("V")
  eq(#linewise, 1)
  eq(linewise[1][1], "block")
  eq(linewise[1][2][1]:match("^```%S+ .-#L%d+%-L%d+$") ~= nil, true)
end

T["prefill_appends_quote_for_characterwise_selection"] = function()
  local characterwise = run_prefill("v")
  eq(#characterwise, 1)
  eq(characterwise[1][1], "quote")
end

return T
