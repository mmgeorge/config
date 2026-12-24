local rpc = require("forge.rpc")
local text_generation = require("forge.integrations.text_generation")

local function settings_for(purpose)
  local store = {}
  local config = require("forge.infra.config")

  ---@class ForgeBackgroundModel
  ---@field model string
  ---@field thinking? string
  ---@field service_tier? 'default'|'fast'|'ultrafast'

  ---@class ForgeBackgroundPreferences
  ---@field provider? string Background provider; the host fills in the registry default.
  ---@field models table<string, ForgeBackgroundModel>

  ---@class ForgeBackgroundSettings
  ---@field revision integer
  ---@field settings ForgeBackgroundPreferences

  ---@return ForgeBackgroundPreferences
  local function defaults()
    local models = {}
    local choices = vim.deepcopy(config.options.background_generation or {})
    if purpose == "commit" then
      for provider, choice in pairs(config.options.commit_generation or {}) do choices[provider] = choice end
    end
    for provider, choice in pairs(choices) do
      models[provider] = { model = choice.model, thinking = choice.reasoning_effort, service_tier = choice.service_tier or "default" }
    end
    return { provider = (purpose == "commit" and config.options.commit_provider or config.options.background_provider), models = models }
  end

  --- Read or save one revision of globally shared Background preferences.
  ---@param snapshot ForgeBackgroundSettings?
  ---@param preferences ForgeBackgroundPreferences?
  ---@param callback fun(snapshot: ForgeBackgroundSettings?, failure: string?)
  ---@param target? {scope?: string, workspace?: string}
  function store.request(snapshot, preferences, callback, target)
    text_generation.load_config(function(generation, failure)
      if not generation then callback(nil, failure) return end
      local baseline = defaults()
      rpc.background_settings({
        data_root = generation.data_root, defaults = baseline, purpose = purpose,
        expected_revision = snapshot and snapshot.revision, settings = preferences,
        scope = target and target.scope, workspace = target and target.workspace or vim.uv.cwd(),
        global_config_dir = require("forge.infra.user_config").root,
      }, function(result, request_failure)
        if request_failure then callback(nil, request_failure)
        elseif type(result) ~= "table" or type(result.settings) ~= "table" or type(result.settings.provider) ~= "string" then
          callback(nil, "Invalid Background settings response")
        else
          for _, choice in pairs(result.settings.models) do
            if choice.thinking == vim.NIL then choice.thinking = nil end
          end
          callback(result)
        end
      end)
    end)
  end

  ---@param snapshot ForgeBackgroundSettings
  ---@return string provider The saved Background provider, independent of the active chat.
  function store.provider(snapshot)
    return snapshot.settings.provider
  end

  ---@param snapshot ForgeBackgroundSettings
  ---@param provider string
  ---@return ForgeBackgroundModel
  function store.model(snapshot, provider)
    return assert(snapshot.settings.models[provider],
      "Background settings have no model for provider " .. provider .. ". Choose one in /config.")
  end

  --- Build the generation selection every Background consumer sends, from one settings snapshot.
  ---@param snapshot ForgeBackgroundSettings
  ---@return ForgeBackgroundSelection selection
  ---@return ForgeBackgroundModel choice The provider's saved model choice, for progress labels.
  function store.selection(snapshot)
    local provider = store.provider(snapshot)
    local choice = store.model(snapshot, provider)
    return { provider = provider, model = choice.model, reasoning_effort = choice.thinking,
      service_tier = choice.service_tier }, vim.deepcopy(choice)
  end

  return store
end

local settings = { background = settings_for("background"), utility = settings_for("commit") }

---Resolve the saved Utility provider and model used for commit messages and generated names.
---@param current fun(): boolean
---@param callback fun(config?: ForgeTextGenerationConfig, failure?: string)
---@param workspace? string
function settings.utility_config(current, callback, workspace)
  settings.utility.request(nil, nil, function(snapshot, failure)
    if not current() then return end
    if not snapshot then callback(nil, failure) return end
    local ok, selection = pcall(settings.utility.selection, snapshot)
    if not ok then callback(nil, tostring(selection)) return end
    text_generation.load_config(callback, selection)
  end, { workspace = workspace })
end

return settings
