local BackgroundConfiguration = {}
BackgroundConfiguration.__index = BackgroundConfiguration
local rpc = require("forge.rpc")
local picker = require("forge.views.picker")
local notifications = require("forge.infra.notifications")
local model_options = require("forge.views.harness.model_options")
local threshold = require("forge.views.harness.compaction_threshold")

---@class ForgeBackgroundConfigurationOptions
---@field purpose? "commit" Use isolated generation selections instead of Background settings.
---@field session_id? string Root session that owns catalog requests; absent when editing global defaults.
---@field host table
---@field current fun(): boolean
---@field changed fun()
---@field reopen fun()
---@field target? fun(): {scope: string, workspace: string}
---@field persisted? fun(complete: fun())

---@class ForgeBackgroundModelCatalog
---@field models ForgeHarnessModel[]
---@field capability {fast_mode?: boolean, ultrafast_mode?: boolean}

---@class ForgeBackgroundConfiguration
---@field options ForgeBackgroundConfigurationOptions
---@field snapshot? ForgeBackgroundSettings
---@field catalog? ForgeBackgroundModelCatalog Model catalog of `catalog_key`, the provider it was read for.
---@field catalog_key? string
---@field pending boolean
---@field failure? string
---@field revision integer

--- Report whether a provider can run tool-free Background sessions.
---@param descriptor ForgeHarnessProviderConfig
---@return boolean
local function supports_background(descriptor)
  return descriptor.background_generation ~= nil
    or ((descriptor.capability or {}).integration or {}).background_generation == true
end

---@param options ForgeBackgroundConfigurationOptions
---@return ForgeBackgroundConfiguration
function BackgroundConfiguration.new(options)
  local self = setmetatable({ options = options, pending = false, revision = 0, label = options.purpose == "commit" and "Utility" or "Background",
    store = require(options.purpose == "commit" and "forge.integrations.commit_settings" or "forge.integrations.background_settings"),
  }, BackgroundConfiguration)
  self:reload()
  return self
end

function BackgroundConfiguration:reload()
  local options = self.options
  self.revision = self.revision + 1
  local revision = self.revision
  self.pending = false
  self.snapshot, self.failure, self.catalog_key, self.catalog = nil, nil, nil, nil
  self.store.request(nil, nil, function(snapshot, failure)
    if not options.current() or revision ~= self.revision then return end
    self.snapshot, self.failure = snapshot, failure
    if failure then notifications.error(failure, (self.label .. " settings")) end
    self:load_models()
    options.changed()
  end, options.target and options.target())
end

---@return string?
function BackgroundConfiguration:provider()
  return self.snapshot and self.store.provider(self.snapshot)
end

local function request_models(session_id, provider, callback)
  if session_id then
    rpc.active.agent_model_list(session_id, { provider = provider }, callback)
  else
    rpc.settings_get(nil, { provider = provider, include_models = true }, function(settings, failure)
      callback(settings and settings.model_catalog, failure)
    end)
  end
end

--- Read the selected provider's catalog through the root session, which can list any provider.
---@param on_loaded? fun(catalog: ForgeBackgroundModelCatalog)
function BackgroundConfiguration:load_models(on_loaded)
  local provider = self:provider()
  if not provider then return end
  if self.catalog_key == provider then
    if on_loaded and self.catalog then on_loaded(self.catalog) end
    return
  end
  self.catalog_key, self.catalog = provider, nil
  self.revision = self.revision + 1
  local revision = self.revision
  request_models(self.options.session_id, provider,
    function(catalog, failure)
      if not self.options.current() or revision ~= self.revision then return end
      if not failure and (type(catalog) ~= "table" or type(catalog.models) ~= "table") then
        failure = "Invalid model catalog for " .. provider
      end
      if failure then
        self.failure = failure
        notifications.error(failure, (self.label .. " models"))
      else
        catalog.models = model_options.choices(catalog.models)
        self.failure, self.catalog = nil, catalog
        if on_loaded then on_loaded(catalog) end
      end
      self.options.changed()
    end)
end

---@return ForgeHarnessModel[]?
function BackgroundConfiguration:model_list()
  return self.catalog and self.catalog.models
end

---@return ForgeBackgroundModel?
function BackgroundConfiguration:model()
  local provider = self:provider()
  local selected = provider and self.snapshot.settings.models[provider] or nil
  local model = model_options.preselect(self:model_list(), selected and selected.model)
  if not model then return selected end
  local effort = selected and selected.model == model.id and selected.thinking or model.selected_reasoning
  return { model = model.id, thinking = model_options.thinking(model, effort),
    service_tier = selected and selected.service_tier }
end

function BackgroundConfiguration:descriptor()
  local selected = self:model()
  return model_options.find(self:model_list(), selected and selected.model)
end

---@return string[]
function BackgroundConfiguration:speed_values()
  return model_options.speeds(self:descriptor(), self.catalog and self.catalog.capability or {})
end

function BackgroundConfiguration:fields()
  local selected = self:model()
  local provider = self:provider()
  local disabled = self.pending and ("Saving " .. self.label .. " settings") or not self.snapshot and (self.failure or ("Loading " .. self.label .. " settings")) or nil
  local catalog_disabled = disabled or not self.catalog and (self.failure or ("Loading " .. self.label .. " models")) or nil
  if self.catalog and #self.catalog.models == 0 then catalog_disabled = "The provider advertised no concrete models." end
  local policy = self.snapshot and self.snapshot.settings.auto_compaction
  local fields = {
    provider = { id = "background-provider", kind = "choice", label = "Provider",
      value = provider and model_options.provider_label(provider) or "Loading…", disabled_reason = disabled },
    model = { id = "background-model", kind = "choice",
      value = self.catalog and #self.catalog.models == 0 and "No concrete model"
        or model_options.label(self:model_list(), selected and selected.model),
      disabled_reason = catalog_disabled },
    compact = { id = "background-compact", kind = "toggle", label = "Compact", value = policy and policy.enabled == true,
      disabled_reason = disabled },
    threshold = { id = "background-threshold", kind = "choice", label = "Threshold", value = threshold.label(policy and policy.threshold_tokens or 128000),
      disabled_reason = disabled, muted = not (policy and policy.enabled) },
  }
  local capability = self.catalog and self.catalog.capability or {}
  if selected and selected.thinking and capability.effort_selection ~= false
    and #model_options.reasoning_choices(self:descriptor()) > 0 then
    fields.thinking = { id = "background-thinking", kind = "choice", label = "Thinking",
      value = selected.thinking, disabled_reason = catalog_disabled }
  end
  if self.options.purpose == "commit" or #self:speed_values() > 1 or (capability.fast_mode or capability.ultrafast_mode)
    and selected and selected.service_tier and selected.service_tier ~= "default" then
    local tier = selected and selected.service_tier or "default"
    local value = vim.tbl_contains(self:speed_values(), tier) and tier or (tier .. " (unsupported)")
    fields.speed = { id = "background-speed", kind = "choice", label = "Speed",
      value = value, disabled_reason = catalog_disabled or (#self:speed_values() == 1
        and tier == "default" and "This model only supports default speed" or nil) }
  end
  if self.options.purpose == "commit" then
    fields.compact, fields.threshold = nil, nil
    for _, field in pairs(fields) do field.id = field.id:gsub("^background%-", "commit-") end
  end
  return fields
end

--- Apply this editor's changed fields to the latest saved purpose settings.
---@param previous table
---@param desired table
---@param current table
---@return table
local function apply_changes(previous, desired, current)
  local result = vim.deepcopy(current)
  local keys = vim.tbl_extend("force", previous, desired)
  for key in pairs(keys) do
    if not vim.deep_equal(previous[key], desired[key]) then
      if type(previous[key]) == "table" and type(desired[key]) == "table" then
        result[key] = apply_changes(previous[key], desired[key], current[key] or {})
      else
        result[key] = vim.deepcopy(desired[key])
      end
    end
  end
  return result
end

---@param preferences ForgeBackgroundPreferences
---@param back? boolean
function BackgroundConfiguration:save(preferences, back)
  if self.pending then return end
  local previous = self.snapshot.settings
  local target = self.options.target and self.options.target()
  self.pending = true
  self.options.changed()
  local function saved(snapshot, failure)
    if not self.options.current() or (target and not vim.deep_equal(target, self.options.target())) then return end
    self.pending = false
    if failure then
      notifications.error(failure, (self.label .. " settings"))
      self.store.request(nil, nil, function(current, read_failure)
        if not self.options.current() then return end
        if read_failure then notifications.error(read_failure, (self.label .. " settings")) end
        if current then self.snapshot = current self:load_models() end
        if back then self.options.reopen() else self.options.changed() end
      end, target)
      return
    end
    self.snapshot = snapshot
    self:load_models()
    local function refresh()
      if back then self.options.reopen() else self.options.changed() end
    end
    if self.options.persisted then self.options.persisted(refresh) else refresh() end
  end
  -- Main and both generation sections share a settings revision. Rebase this edit on
  -- the current purpose settings before writing, preserving other fields changed elsewhere.
  self.store.request(nil, nil, function(current, failure)
    if not self.options.current() then return end
    if failure then saved(nil, failure) return end
    self.store.request(current, apply_changes(previous, preferences, current.settings), saved, target)
  end, target)
end

---@return ForgeBackgroundPreferences
function BackgroundConfiguration:preferences()
  local preferences = vim.deepcopy(self.snapshot.settings)
  local provider = self:provider()
  if provider and self:descriptor() then preferences.models[provider] = self:model() end
  return preferences
end

--- Save one model choice for `provider`, keeping only a speed the chosen model supports.
---@param preferences ForgeBackgroundPreferences
---@param provider string
---@param catalog ForgeBackgroundModelCatalog
---@param model string
---@param thinking? string
---@param tier? string
---@return ForgeBackgroundPreferences
local function with_model(preferences, provider, catalog, model, thinking, tier)
  local choice = preferences.models[provider] or {}
  preferences.models[provider] = choice
  choice.model, choice.thinking = model, thinking
  if tier then choice.service_tier = tier end
  local speeds = model_options.speeds(model_options.find(catalog.models, model), catalog.capability or {})
  if not vim.tbl_contains(speeds, choice.service_tier or "default") then choice.service_tier = "default" end
  return preferences
end

---@param model string
---@param thinking? string
---@param back? boolean
---@param tier? string
function BackgroundConfiguration:select_model(model, thinking, back, tier)
  self:save(with_model(self:preferences(), self:provider(), self.catalog, model, thinking, tier), back)
end

--- Switch the Background provider. A provider with a saved model keeps it; otherwise the
--- catalog's default model is chosen before saving, so the host never stores a provider
--- without a model to run.
---@param direction integer
function BackgroundConfiguration:change_provider(direction)
  local current = self:provider()
  local provider = model_options.cycle(model_options.providers(function(descriptor)
    if self.options.purpose == "commit" then
      return true
    end
    return supports_background(descriptor)
  end, current), current, direction)
  if not provider or provider == current then return end
  local preferences = self:preferences()
  preferences.provider = provider
  self.pending = true
  self.options.changed()
  request_models(self.options.session_id, provider,
    function(catalog, failure)
      if not self.options.current() then return end
      self.pending = false
      local saved = preferences.models[provider]
      local model = not failure and type(catalog) == "table"
        and model_options.preselect(catalog.models, saved and saved.model) or nil
      if not model then
        notifications.error(failure or ("No concrete models available for " .. provider), (self.label .. " models"))
        self.options.changed()
        return
      end
      local effort = saved and saved.model == model.id and saved.thinking or model.selected_reasoning
      self:save(with_model(preferences, provider, catalog, model.id, model_options.thinking(model, effort)))
    end)
end

---@param id string
---@param direction integer
---@return boolean handled
function BackgroundConfiguration:change(id, direction)
  if self.options.purpose == "commit" then id = id:gsub("^commit%-", "background-") end
  if not id:match("^background%-") then return false end
  if not self.snapshot or self.pending then return true end
  local model_list = self:model_list()
  if id == "background-provider" then
    self:change_provider(direction)
  elseif id == "background-compact" then
    local preferences = self:preferences()
    preferences.auto_compaction.enabled = not preferences.auto_compaction.enabled
    self:save(preferences)
  elseif id == "background-threshold" then
    local preferences = self:preferences()
    preferences.auto_compaction.threshold_tokens = threshold.change(preferences.auto_compaction.threshold_tokens, direction)
    self:save(preferences)
  elseif id == "background-model" and model_list and #model_list > 0 then
    local selected = self:model()
    local ids = vim.tbl_map(function(model) return model.id end, model_list)
    local model = model_options.find(model_list, model_options.cycle(ids, selected and selected.model, direction))
    self:select_model(model.id, model_options.thinking(model, model.selected_reasoning))
  elseif id == "background-thinking" then
    local model = self:descriptor()
    local values = model_options.reasoning_choices(model)
    if #values == 0 then return true end
    self:select_model(model.id, model_options.cycle(values, self:model().thinking, direction))
  elseif id == "background-speed" then
    local values = self:speed_values()
    local preferences = self:preferences()
    local choice = preferences.models[self:provider()]
    if #values == 1 and (choice.service_tier or "default") == values[1] then return true end
    choice.service_tier = model_options.cycle(values, choice.service_tier or "default", direction)
    self:save(preferences)
  end
  return true
end

---@param id string
---@return boolean handled
function BackgroundConfiguration:open(id)
  if self.options.purpose == "commit" then id = id:gsub("^commit%-", "background-") end
  if not id:match("^background%-") then return false end
  if not self.snapshot or self.pending then return true end
  if id == "background-provider" then return self:change(id, 1) end
  if id == "background-model" then
    local model_list = self:model_list()
    if not model_list or #model_list == 0 then return true end
    local selected = self:model()
    local models = vim.deepcopy(model_list)
    for _, model in ipairs(models) do
      model.context_window = {}
      if selected and model.id == selected.model then model.selected_reasoning = selected.thinking end
    end
    picker.close(false)
    require("forge.views.harness.model_picker").open({ host = self.options.host, model_list = models,
      provider = self:provider(),
      capability = self.catalog.capability or {}, current_speed = selected and selected.service_tier,
      current_model = selected and selected.model, is_current = self.options.current, on_close = self.options.reopen,
      on_confirm = function(value)
        picker.close(false)
        self:select_model(value.model, value.effort, true, value.service_tier)
      end })
    return true
  end
  if id == "background-compact" or id == "background-speed" then return self:change(id, 1) end
  if id == "background-threshold" then
    threshold.open({ host = self.options.host, value = self.snapshot.settings.auto_compaction.threshold_tokens,
      on_close = self.options.reopen, on_select = function(value)
        if not self.options.current() then return end
        local preferences = self:preferences()
        preferences.auto_compaction.threshold_tokens = value
        self:save(preferences, true)
      end })
    return true
  end
  local options = {}
  local model = self:descriptor()
  local selected = self:model()
  for _, value in ipairs(model_options.reasoning_choices(model)) do options[#options + 1] = { id = value, label = value } end
  if #options == 0 then return true end
  local selected_index = 1
  for index, option in ipairs(options) do if selected and option.id == tostring(selected.thinking) then selected_index = index end end
  picker.close(false)
  picker.open({ owner = "harness-" .. id, host = self.options.host,
    page_list = { { id = id, title = self.label .. " thinking", option_list = options, selected_index = selected_index } },
    on_close = self.options.reopen, on_confirm = function(result)
      picker.close(false)
      self:select_model(model.id, result.option.id, true)
    end })
  return true
end

return BackgroundConfiguration
