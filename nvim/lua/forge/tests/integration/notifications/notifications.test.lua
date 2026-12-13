local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function snapshot(document)
  local path = "nvim/lua/forge/tests/fixtures/protocol/notification.json"
  local recorded = vim.json.decode(table.concat(vim.fn.readfile(path), "\n"))
  recorded.document = document
  return recorded
end

T["moving_the_cursor_cancels_a_pending_notification_open"] = function()
  local notifications = require("forge.notifications")
  local deliver, opened
  local state = notifications.open({
    open_effect = function(effect) opened = effect end,
    on_error = error,
    request = function(params, callback)
      if params.operation == "open" then
        callback({ snapshot = snapshot(params.document), more = false })
      elseif params.operation == "act" and params.input.action == "open" then
        local effect = vim.tbl_extend("force", params.input, { id = "open", kind = "open" })
        deliver = function() callback({ more = false, effect = effect }) end
      elseif params.operation == "act" then
        callback({ more = false })
      else
        callback(nil)
      end
    end,
  })
  MiniTest.finally(function() pcall(notifications.close, state) end)
  local function ready() return not state.pending and #state.queue == 0 end
  wait_until(ready, "notifications did not open")
  local _, row = state.replica.sequence:position("notification:9007199254740993")
  vim.api.nvim_win_set_cursor(0, { row + 1, 0 })
  notifications.open_current()
  wait_until(function() return deliver end, "open request did not arrive")
  vim.api.nvim_win_set_cursor(0, { row + 2, 0 })
  deliver()
  wait_until(ready, "delayed open did not settle")
  eq(opened, nil)
  eq(vim.api.nvim_win_get_cursor(0), { row + 2, 0 })
end

T["closing_before_open_releases_the_document_without_stealing_focus"] = function()
  local notifications = require("forge.notifications")
  local origin = vim.api.nvim_get_current_buf()
  local deliver, closed
  local state = notifications.open({ on_error = error, request = function(params, callback)
    if params.operation == "open" then
      deliver = function() callback({ snapshot = snapshot(params.document), more = false }) end
    elseif params.operation == "close" then
      closed = params.document
      callback(true)
    else
      callback(nil)
    end
  end })
  notifications.close(state)
  deliver()
  wait_until(function() return closed end, "late open left a document alive")
  eq(vim.api.nvim_get_current_buf(), origin)
end

return T
