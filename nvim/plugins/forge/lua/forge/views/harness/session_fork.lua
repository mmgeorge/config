local rpc = require("forge.rpc")
local M = {}
local client = require("forge.client")
local exchange_picker = require("forge.views.harness.exchange_picker")
local notifications = require("forge.infra.notifications")
local picker = require("forge.views.picker")

---Check whether Harness can fork without a selected checkpoint.
---@param capability? { live_fork?: boolean, native_fork?: boolean }
---@return boolean
function M.supported(capability)
  return capability ~= nil and (capability.live_fork == true or capability.native_fork == true)
end

---@class ForgeSessionForkBoundary
---@field id string
---@field turn_id string

---@class ForgeSessionForkPicker
---@field id string
---@field owner? string
---@field host fun(): table
---@field current fun(): boolean
---@field preview? fun(): ForgeHarnessExchangePreview?
---@field refused? fun()
---@field choose fun(boundary: ForgeSessionForkBoundary)

---@param options ForgeSessionForkPicker
function M.pick_exchange(options)
  local generation = client.host_get_generation()
  local function current()
    return options.current() and client.host_get_generation() == generation
  end
  rpc.session.fork_turn_list(options.id, {}, function(rows, failure)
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
        column_headers = { "Time", "Checkpoint", "Details" },
        flexible_column = 3,
        empty_text = "This session has no finished exchanges available to fork.",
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
