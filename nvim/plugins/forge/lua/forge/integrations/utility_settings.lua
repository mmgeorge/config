local config = require("forge.infra.config")
local rpc = require("forge.rpc")
local text_generation = require("forge.integrations.text_generation")
local M = {}

---@class ForgeUtilityModel
---@field model string
---@field thinking? string
---@field service_tier? 'default'|'fast'|'ultrafast'

---@class ForgeUtilityPreferences
---@field provider? string Utility provider; the host fills in the registry default.
---@field models table<string, ForgeUtilityModel>

---@class ForgeUtilitySettings
---@field revision integer
---@field settings ForgeUtilityPreferences

---@return ForgeUtilityPreferences
local function defaults()
  local models = {}
  for provider, choice in pairs(config.options.commit_generation or {}) do
    models[provider] = { model = choice.model, thinking = choice.reasoning_effort, service_tier = choice.service_tier or "default" }
  end
  return { provider = config.options.commit_provider, models = models }
end

--- Read or save one revision of the shared Utility preferences.
---@param snapshot ForgeUtilitySettings?
---@param preferences ForgeUtilityPreferences?
---@param callback fun(snapshot: ForgeUtilitySettings?, failure: string?)
---@param target? {scope?: string, workspace?: string}
function M.request(snapshot, preferences, callback, target)
  text_generation.load_config(function(generation, failure)
    if not generation then callback(nil, failure) return end
    rpc.utility_settings({
      data_root = generation.data_root, defaults = defaults(),
      expected_revision = snapshot and snapshot.revision, settings = preferences,
      scope = target and target.scope, workspace = target and target.workspace or vim.uv.cwd(),
      global_config_dir = require("forge.infra.user_config").root,
    }, function(result, request_failure)
      if request_failure then callback(nil, request_failure)
      elseif type(result) ~= "table" or type(result.settings) ~= "table" or type(result.settings.provider) ~= "string" then
        callback(nil, "Invalid Utility settings response")
      else
        callback(result)
      end
    end)
  end)
end

--- Build the generation selection from one settings snapshot.
---@param snapshot ForgeUtilitySettings
---@return ForgeUtilitySelection selection
---@return ForgeUtilityModel choice The provider's saved model choice, for progress labels.
function M.selection(snapshot)
  local provider = snapshot.settings.provider
  local choice = assert(snapshot.settings.models[provider],
    "Utility settings have no model for provider " .. provider .. ". Choose one in /config.")
  return { provider = provider, model = choice.model, reasoning_effort = choice.thinking,
    service_tier = choice.service_tier }, vim.deepcopy(choice)
end

---Resolve the saved Utility provider and model used for generated names.
---@param current fun(): boolean
---@param callback fun(config?: ForgeTextGenerationConfig, failure?: string)
---@param workspace? string
function M.load_config(current, callback, workspace)
  M.request(nil, nil, function(snapshot, failure)
    if not current() then return end
    if not snapshot then callback(nil, failure) return end
    local ok, selection = pcall(M.selection, snapshot)
    if not ok then callback(nil, tostring(selection)) return end
    text_generation.load_config(callback, selection)
  end, { workspace = workspace })
end

return M
