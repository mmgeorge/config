local rpc = require("forge.rpc")
local M = {}
local notifications = require("forge.infra.notifications")

--- Load provider feature metadata and the settings in use by the host.
---@param current fun():boolean
---@param changed fun()
function M.new(current, changed)
  local rows = {}
  local failure
  ---@class ForgeProviderFeatureController
  local controller = {}

  local function finish(problem)
    if not current() then return end
    failure = problem
    if problem then notifications.error(problem, "Provider settings") end
    changed()
  end

  function controller.load()
    rpc.settings_get(nil, { provider_features_only = true }, function(result, problem)
      if not current() then return end
      rows = not problem and result.provider_features or {}
      finish(problem)
    end)
  end

  ---@param page ForgePickerPage
  function controller.populate(page)
    page.empty_text = failure or "Loading provider settings…"
    local restart = false
    for _, row in ipairs(rows) do
      local feature = row.feature
      local id = row.provider .. "." .. feature.id
      local managed = not feature.editable
      page.option_list[#page.option_list + 1] = {
        id = id, label = feature.label, section = row.section,
        fields = { {
          id = id, kind = "toggle", value = row.saved,
          description = feature.description, read_only = managed, default = row.default,
          suffix = managed and " (managed)" or nil,
        } },
      }
      restart = restart or row.saved ~= row.running
    end
    if restart then
      page.content_list = { {
        text = "Changes apply after restarting the provider", group = "ForgeHarnessOption",
      } }
    end
  end

  return controller
end

return M
