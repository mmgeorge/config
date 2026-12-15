local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function snapshot(document)
  local recorded = mock_client.recording("notification.json")
  recorded.document = document
  return recorded
end

T["moving_the_cursor_cancels_a_pending_notification_open"] = function()
  local notifications = require("forge.notifications")
  local state
  MiniTest.finally(function() if state then pcall(notifications.close, state) end end)
  local host = mock_client.new()
  local document = require("forge.rpc").github.notification_document
  host:handle(document, function(request)
    local params = request.spec.params
    if params.operation == "open" then
      request:reply({ snapshot = snapshot(params.document), more = false })
    elseif params.operation == "act" then
      if params.input.action ~= "open" then request:reply({ more = false }) end
    else
      request:reply(nil)
    end
  end)
  local opened
  state = notifications.open({
    open_effect = function(effect) opened = effect end,
    on_error = error,
  })
  local function ready() return not state.pending and #state.queue == 0 end
  wait_until(ready, "notifications did not open")
  eq(vim.api.nvim_buf_get_name(state.replica.buffer), "NotificationInbox://inbox")
  local _, row = state.replica.sequence:position("notification:9007199254740993")
  vim.api.nvim_win_set_cursor(0, { row + 1, 0 })
  notifications.open_current()
  local pending = host:take(document)
  local effect = vim.tbl_extend("force", pending.spec.params.input, { id = "open", kind = "open" })
  vim.api.nvim_win_set_cursor(0, { row + 2, 0 })
  pending:reply({ more = false, effect = effect })
  wait_until(ready, "delayed open did not settle")
  eq(opened, nil)
  eq(vim.api.nvim_win_get_cursor(0), { row + 2, 0 })
end

T["closing_before_open_releases_the_document_without_stealing_focus"] = function()
  local notifications = require("forge.notifications")
  local origin = vim.api.nvim_get_current_buf()
  local host = mock_client.new()
  local document = require("forge.rpc").github.notification_document
  host:defer(document)
  local state = notifications.open({ on_error = error })
  local pending = host:take(document)
  eq(pending.spec.params.operation, "open")
  notifications.close(state)
  pending:reply({ snapshot = snapshot(state.document), more = false })
  local close = host:take(document)
  eq(close.spec.params.operation, "close")
  eq(close.spec.params.document, state.document)
  close:reply(true)
  eq(vim.api.nvim_get_current_buf(), origin)
end

return T
