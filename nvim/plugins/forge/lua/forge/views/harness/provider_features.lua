local rpc = require("forge.rpc")
local M = {}
local notifications = require("forge.infra.notifications")

--- Load provider feature metadata and the settings in use by the host.
---@param workspace string
---@param current fun():boolean
---@param changed fun()
function M.new(workspace, current, changed)
  local rows = {}
  local failure
  local revision = 0
  ---@class ForgeProviderFeatureController
  local controller = {}

  local function finish(problem)
    if not current() then return end
    failure = problem
    if problem then notifications.error(problem, "Provider settings") end
    changed()
  end

  function controller.load()
    revision = revision + 1
    local request = revision
    rpc.settings_get(nil, { workspace = workspace, provider_features_only = true }, function(result, problem)
      if request ~= revision or not current() then return end
      rows = not problem and result.provider_features or {}
      finish(problem)
    end)
  end

  ---@param page ForgePickerPage
  function controller.populate(page)
    page.empty_text = failure or "Loading provider settings…"
    for _, row in ipairs(rows) do
      local feature = row.feature
      local id = row.provider .. "." .. feature.id
      local managed = not feature.editable
      local pending = row.saved ~= row.running
      local status = ("Saved %s · Running %s"):format(row.saved and "on" or "off", row.running and "on" or "off")
      local timing = managed and "The provider manages this feature." or "Changes take effect after restarting the Forge host."
      page.option_list[#page.option_list + 1] = {
        id = id, label = feature.label, section = row.section,
        fields = { {
          id = id, kind = "toggle", value = row.saved,
          description = table.concat({ status, timing, feature.description }, "\n"), read_only = managed, default = row.default,
          suffix = managed and " (managed)" or pending and " (restart pending)" or nil,
        } },
      }
    end
  end

  return controller
end

return M
