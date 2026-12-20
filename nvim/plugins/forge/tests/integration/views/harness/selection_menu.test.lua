local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })

local mouse_key = { press = "<LeftMouse>", drag = "<LeftDrag>", release = "<LeftRelease>", move = "<MouseMove>" }
local function mouse(action, row, column)
  -- Position the headless pointer, then feed the event through normal mappings.
  -- getchar filters releases, which use the preceding press or drag position.
  if action ~= "release" then
    vim.api.nvim_input_mouse("left", action == "drag" and "drag" or "press", "", 0, row - 1, column - 1)
    vim.fn.getchar(0)
  end
  keymap.feed(mouse_key[action], "xt!")
end

local function toolbar()
  for _, window in ipairs(vim.api.nvim_list_wins()) do
    local config = vim.api.nvim_win_get_config(window)
    if config.relative == "editor" then return config, vim.api.nvim_win_get_buf(window) end
  end
end

local function select_text(row)
  vim.cmd.redraw()
  local start = vim.fn.screenpos(0, row, 1)
  mouse("press", start.row, start.col)
  mouse("drag", start.row, start.col + 4)
  mouse("release", start.row, start.col + 4)
  isolation.drain_scheduled_work()
  eq(vim.fn.mode(), "v")
  local config, content = toolbar()
  assert(config, "missing selection menu")
  return config.row + 2, config.col + 2, content
end

local function setup()
  require("forge").setup({})
  local state = require("forge.session").harness
  state.session = { id = "source" }
  state.capability = { native_fork = true }
  MiniTest.finally(function() pcall(keymap.feed, "<Esc>") end)
  return state
end

T["mouse quote appends to the transcript draft without moving the selection on hover"] = function()
  local state = setup()
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab =
    require("forge.views.harness.layout").open("source")
  vim.bo[state.transcript_buf].modifiable = true
  buffer.set(state.transcript_buf, { "alpha beta" })
  buffer.set(state.composer_buf, { "Existing draft" })
  vim.api.nvim_set_current_win(state.transcript_win)
  local row, column, content = select_text(1)
  eq(row, vim.fn.screenpos(0, 1, 1).row + 2)
  eq(buffer.text(content), " Quote  Explain ")
  mouse("move", row, column + 2)
  vim.cmd.redraw()
  local marks = vim.api.nvim_buf_get_extmarks(content, -1, 0, -1, { details = true })
  eq(marks[1][4].hl_group, "ForgeSelectionHover")
  eq(vim.api.nvim_get_current_win(), state.transcript_win)
  eq(vim.fn.mode(), "v")
  mouse("press", row, column + 2)
  mouse("release", row, column + 2)
  isolation.drain_scheduled_work()
  eq(buffer.lines(state.composer_buf), { "Existing draft", "", "> alpha", "", "" })
  eq(vim.api.nvim_get_current_win(), state.composer_win)
end

local function capture_aside()
  local host = mock_client.new()
  local fork = require("forge.rpc").session.fork
  local request_spec
  host:handle(fork, function(request)
    request_spec = request.spec
    request:reply(mock_client.attachment(request.spec.params, { session = { id = "child" } }))
  end)
  stub(require("forge.views.harness.session_navigation"), "open_fork", function()
    return { input = { session_id = "child" } }
  end)
  local prompt
  stub(require("forge.views.harness.input_state"), "submit", function(_, text) prompt = text end)
  return function()
    eq(request_spec.session_id, "source")
    eq(request_spec.params.aside, true)
    assert(prompt and prompt:find("Explain") and prompt:find("> alpha\n") and not prompt:find("beta"), vim.inspect(prompt))
    return prompt
  end
end

T["editor explain sends the selection to an aside without taking the main draft"] = function()
  local state = setup()
  state.capability = { live_fork = true, native_fork = false }
  local session = require("forge.session")
  session.register_harness("source", state)
  session.activate_session("source", "mock")
  state.composer_buf = buffer.scratch({ "keep draft" })
  local aside = capture_aside()
  buffer.set(0, { "", "", "", "", "alpha beta" })
  local row, column = select_text(5)
  eq(row, vim.fn.screenpos(0, 5, 1).row - 2)
  mouse("press", row, column + 13)
  mouse("release", row, column + 13)
  isolation.drain_scheduled_work()
  eq(buffer.lines(state.composer_buf), { "keep draft" })
  eq(aside():find("Location: line 5", 1, true) ~= nil, true)
end

T["transcript explain uses the displayed session even when another session is active"] = function()
  local state = setup()
  require("forge.session").activate_session("other", "mock")
  local aside = capture_aside()
  state.transcript_buf = vim.api.nvim_get_current_buf()
  buffer.set(0, { "alpha beta" })
  local row, column = select_text(1)
  mouse("press", row, column + 13)
  mouse("release", row, column + 13)
  isolation.drain_scheduled_work()
  eq(aside():find("Location:", 1, true), nil)
end

T["only a drag opens the menu and escape restores mouse tracking"] = function()
  local state = setup()
  local session = require("forge.session")
  session.register_harness("source", state)
  session.activate_session("source", "mock")
  state.capability.native_fork = false
  buffer.set(0, { "alpha beta" })
  vim.o.mousemoveevent = false
  keymap.feed("v3l")
  isolation.drain_scheduled_work()
  eq(toolbar(), nil)
  keymap.feed("<Esc>")
  local _, _, content = select_text(1)
  eq(buffer.text(content), " Quote ")
  eq(vim.o.mousemoveevent, true)
  keymap.feed("<Esc>")
  isolation.drain_scheduled_work()
  eq(toolbar(), nil)
  eq(vim.o.mousemoveevent, false)
  mouse("press", 1, 2)
  mouse("release", 1, 2)
  isolation.drain_scheduled_work()
  eq(toolbar(), nil)
end

return T
