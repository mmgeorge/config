local M = {}
local client = require("forge.client")
local exchange_picker = require("forge.views.harness.exchange_picker")
local notifications = require("forge.infra.notifications")
local perf = require("forge.infra.perf")
local picker = require("forge.views.picker")

---@class ForgeSessionForkBoundary
---@field id string
---@field turn_id string

---@param id string
---@param options? {name?: string, aside?: boolean, exchange_id?: string, turn_id?: string}
---@param callback fun(result?: table, failure?: string)
function M.create(id, options, callback)
  local params = vim.tbl_extend("force", options or {}, { session_id = id })
  local started = perf.now()
  client.request({ session_id = id, method = "session.fork", params = params }, function(result, failure)
    if failure then
      perf.event("harness", "harness.fork.failed", {
        ms = perf.elapsed_ms(started), source_session_id = id, error = tostring(failure),
      })
    else
      local performance = result and result.fork_performance or {}
      perf.event("harness", "harness.fork.complete", {
        ms = perf.elapsed_ms(started), broker_ms = performance.total_ms,
        source_session_id = id, child_session_id = result and result.session and result.session.id,
      })
      for _, timing in ipairs(performance.timing or {}) do
        perf.event("harness", "harness.fork.phase", {
          phase = timing.phase, ms = timing.duration_ms, source_session_id = id,
        })
      end
    end
    callback(result, failure)
  end)
end

---@class ForgeSessionForkPicker
---@field id string
---@field owner? string
---@field host fun(): table
---@field current fun(): boolean
---@field preview? fun(): ForgeHarnessExchangePreview?
---@field refused? fun()
---@field choose fun(boundary: ForgeSessionForkBoundary)

---@param options ForgeSessionForkPicker
function M.pick_turn(options)
  local generation = client.host_get_generation()
  local function current()
    return options.current() and client.host_get_generation() == generation
  end
  client.request({ session_id = options.id, method = "session.fork.turn.list", params = {} }, function(rows, failure)
    if not current() then return end
    if failure then
      if options.refused then options.refused() end
      notifications.error(failure, "Harness fork")
      return
    end
    local choices, selected = {}, nil
    exchange_picker.append(choices, rows or {}, function(exchange)
      return {
        value = { id = exchange.id, turn_id = exchange.turn_id },
        suffix = " · Turn " .. exchange.turn_ordinal,
        unavailable = exchange.fork_unavailable,
        disabled_reason = exchange.fork_unavailable,
      }
    end)
    for index = #choices, 1, -1 do
      if not choices[index].disabled_reason then selected = index break end
    end
    local preview = options.preview and options.preview()
    picker.open({
      owner = options.owner,
      host = options.host(),
      height_ratio = 0.3,
      page_list = { {
        id = "Fork at",
        title = "Fork at",
        option_list = choices,
        selected_index = selected or #choices,
        wrap_selection = false,
        column_headers = { "Time", "Edits", "Details" },
        flexible_column = 3,
        empty_text = "This session has no settled turns available to fork.",
      } },
      on_change = preview and function(context)
        local destination = context.option and context.option.value
        preview.show(destination and destination.id, context.preview_height)
      end,
      on_dispose = preview and preview.close,
      on_confirm = function(result)
        local boundary = result.option.value
        if current() and boundary.id and boundary.turn_id then options.choose(boundary) end
      end,
    })
  end)
end

return M
