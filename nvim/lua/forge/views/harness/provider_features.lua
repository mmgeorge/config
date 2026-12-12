local M = {}
local client = require("forge.client")
local notifications = require("forge.infra.notifications")

---Provider preferences are global even when the picker belongs to a session.
---@param current fun():boolean
---@param changed fun()
function M.new(current, changed)
  local rows, by_id = {}, {}
  local busy, failure = false, nil
  ---@class ForgeProviderFeatureController
  local controller = {}

  local function finish(problem)
    if not current() then return end
    busy, failure = false, problem
    if problem then notifications.error(problem, "Provider settings") end
    changed()
  end

  ---Read a fresh revision before a save because other tabs can update the same store.
  local function read(callback)
    busy = true
    client.request({ method = "settings.get", params = { provider_features_only = true } }, function(result, problem)
      if not current() then return end
      if problem then finish(problem) return end
      rows, by_id = result.provider_features or {}, {}
      for _, row in ipairs(rows) do
        by_id[row.provider .. "." .. row.feature.id] = row
      end
      callback(result.revision)
    end)
  end

  function controller.load()
    read(function() finish() end)
  end

  function controller.toggle(id)
    local previous = by_id[id]
    if busy or not previous or not previous.feature.editable then return end
    read(function(revision)
      local row = by_id[id]
      if not row or not row.feature.editable or row.saved ~= previous.saved then
        finish("Provider settings changed in another window. Review the updated value and try again.")
        return
      end
      local enabled = not row.saved
      client.request({ method = "settings.update", params = {
        scope = "global", provider = row.provider, expected_revision = revision,
        provider_settings = { features = { [row.feature.id] = enabled } },
      } }, function(_, problem)
        if not current() then return end
        if not problem then row.saved = enabled end
        finish(problem)
      end)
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
          description = feature.description, read_only = managed,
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
