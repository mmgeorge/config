local client = require("forge.client")
local config = require("forge.infra.config")
local notifications = require("forge.infra.notifications")
local rpc = require("forge.rpc")
local session = require("forge.session")
local M = {}

---@class ForgeBackgroundSelection
---@field provider? string Background provider; omitted means the active chat's provider.
---@field model string
---@field reasoning_effort? string
---@field service_tier? 'default'|'fast'|'ultrafast'
---@field auto_compaction? {enabled: boolean, threshold_tokens: integer}

---@class ForgeTextGenerationConfig
---@field provider {kind: string, command: string[]}
---@field model string
---@field reasoning_effort? string
---@field service_tier? 'default'|'fast'|'ultrafast'
---@field auto_compaction? {enabled: boolean, threshold_tokens: integer}
---@field data_root string

--- Resolve isolated generation launch settings from the loaded provider registry.
---@param selection? ForgeBackgroundSelection
---@return ForgeTextGenerationConfig? generation
---@return string? failure
function M.get_config(selection)
  local harness_config = config.options.harness
  local selected = session.harness.session
  local provider = selection and selection.provider or selected and selected.provider or harness_config.provider
  local configured = client.provider_map()[provider]
  if not provider or not configured then return nil, "Unknown Harness provider: " .. tostring(provider) end
  selection = selection or (config.options.background_generation or {})[provider]
  if selection and (type(selection) ~= "table" or type(selection.model) ~= "string" or vim.trim(selection.model) == "") then
    return nil, "Invalid Background-generation model for provider: " .. provider
  end
  ---@type ForgeTextGenerationConfig
  local generation = {
    provider = { kind = provider, command = vim.deepcopy(configured.command or {}) },
    model = selection and selection.model
      or (selected and selected.provider == provider and selected.model or harness_config.model),
    reasoning_effort = selection and selection.reasoning_effort,
    service_tier = selection and selection.service_tier or "default",
    auto_compaction = selection and selection.auto_compaction,
    data_root = vim.fs.joinpath(vim.fn.stdpath("data"), "forge", "harness"),
  }
  return generation
end

--- Load registry defaults before resolving Background settings, without opening a conversation.
---@param callback fun(generation?: ForgeTextGenerationConfig, failure?: string)
---@param selection? ForgeBackgroundSelection
function M.config(callback, selection)
  client.host_start(function(_, startup_failure)
    if startup_failure then callback(nil, startup_failure) return end
    local registry_failure = client.ensure_provider_registry()
    if registry_failure then callback(nil, registry_failure) return end
    callback(M.get_config(selection))
  end)
end

---@param params table
---@param callback ForgeCallback
---@param on_model? fun(model: string) Receives the configured generation model before request dispatch.
---@param selection? ForgeBackgroundSelection
---@return fun() cancel Cancels this generation without stopping the shared host.
function M.request(params, callback, on_model, selection)
  local generation_id, request_id
  local finished = false
  M.config(function(generation, failure)
    if finished then return end
    if not generation then finished = true callback(nil, failure) return end
    local effort = generation.reasoning_effort and (" · thinking " .. generation.reasoning_effort) or ""
    local label = generation.model .. effort
    if on_model then on_model(label .. " (" .. generation.provider.kind .. ")") end
    generation_id = client.host_get_generation()
    request_id = rpc.repository_generation(vim.tbl_extend("force", params, { generation = generation }), function(...)
      finished = true
      callback(...)
    end, function(progress)
      if finished then return end
      local event = progress.event
      if not on_model or type(event) ~= "table" then return end
      if event.kind == "runtime_resolved" and event.data then
        label = (type(event.data.model) == "string" and event.data.model or generation.model) .. effort
        on_model(label)
      elseif event.kind == "reasoning_summary" and type(event.text) == "string" then
        on_model(label .. "\n" .. event.text)
      elseif event.kind == "status" and event.data and type(event.data.reasoning_summary) == "string" then
        on_model(label .. "\n" .. event.data.reasoning_summary)
      end
    end)
  end, selection)
  return function()
    if finished then return end
    finished = true
    if not request_id then callback(nil, "Background generation cancelled") return end
    local disposition = client.cancel_before_dispatch(request_id, generation_id)
    if not disposition then return end
    if disposition == "cancelled" then
      callback(nil, "Background generation cancelled")
      return
    end
    rpc.repository_generation({ operation = "cancel", request_id = request_id }, function(_, cancel_failure)
      if cancel_failure then notifications.error("Could not cancel Background generation: " .. cancel_failure) end
    end)
  end
end

---Resolve the same saved Utility selection as commit generation, including its provider.
---@param current fun(): boolean
---@param callback fun(generation?: ForgeTextGenerationConfig, failure?: string)
---@param workspace? string
function M.utility_config(current, callback, workspace)
  local settings = require("forge.integrations.commit_settings")
  settings.request(nil, nil, function(snapshot, failure)
    if not current() then return end
    if not snapshot then callback(nil, failure) return end
    local ok, selection = pcall(settings.selection, snapshot)
    if not ok then callback(nil, tostring(selection)) return end
    M.config(callback, selection)
  end, { workspace = workspace })
end

return M
