local client = require("forge.client")
local config = require("forge.infra.config")
local notifications = require("forge.infra.notifications")
local rpc = require("forge.rpc")
local session = require("forge.session")
local M = {}

---@class ForgeUtilitySelection
---@field provider? string Omitted means the active chat's provider.
---@field model string
---@field reasoning_effort? string
---@field service_tier? 'default'|'fast'|'ultrafast'

---@class ForgeTextGenerationConfig
---@field provider {kind: string, command: string[]}
---@field model string
---@field reasoning_effort? string
---@field service_tier? 'default'|'fast'|'ultrafast'
---@field data_root string

--- Resolve isolated generation launch settings from the loaded provider registry.
---@param selection? ForgeUtilitySelection
---@return ForgeTextGenerationConfig? generation
---@return string? failure
function M.resolve_config(selection)
  local harness_config = config.options.harness
  local selected = session.harness.session
  local provider = selection and selection.provider or selected and selected.provider or harness_config.provider
  local configured = client.provider_map()[provider]
  if not provider or not configured then return nil, "Unknown Harness provider: " .. tostring(provider) end
  if selection and (type(selection) ~= "table" or type(selection.model) ~= "string" or vim.trim(selection.model) == "") then
    return nil, "Invalid Utility model for provider: " .. provider
  end
  ---@type ForgeTextGenerationConfig
  local generation = {
    provider = { kind = provider, command = vim.deepcopy(configured.command or {}) },
    model = selection and selection.model
      or (selected and selected.provider == provider and selected.model or harness_config.model),
    reasoning_effort = selection and selection.reasoning_effort,
    service_tier = selection and selection.service_tier or "default",
    data_root = vim.fs.joinpath(vim.fn.stdpath("data"), "forge", "harness"),
  }
  return generation
end

---Start the host and load its provider registry before resolving settings.
---@param callback fun(generation?: ForgeTextGenerationConfig, failure?: string)
---@param selection? ForgeUtilitySelection
function M.load_config(callback, selection)
  client.host_start(function(_, startup_failure)
    if startup_failure then callback(nil, startup_failure) return end
    local registry_failure = client.ensure_provider_registry()
    if registry_failure then callback(nil, registry_failure) return end
    callback(M.resolve_config(selection))
  end)
end

---@param params table
---@param callback ForgeCallback
---@param on_model? fun(model: string) Receives the configured generation model before sending the request.
---@param selection? ForgeUtilitySelection
---@return fun() cancel Cancels this generation without stopping the shared host.
function M.request(params, callback, on_model, selection)
  local generation_id, request_id
  local finished = false
  M.load_config(function(generation, failure)
    if finished then return end
    if not generation then finished = true callback(nil, failure) return end
    local effort = generation.reasoning_effort and (" · thinking " .. generation.reasoning_effort) or ""
    if on_model then on_model(generation.model .. effort .. " (" .. generation.provider.kind .. ")") end
    generation_id = client.host_get_generation()
    request_id = rpc.repository_generation(vim.tbl_extend("force", params, { generation = generation }), function(...)
      finished = true
      callback(...)
    end)
  end, selection)
  return function()
    if finished then return end
    finished = true
    if not request_id then callback(nil, "Text generation cancelled") return end
    local disposition = client.cancel_before_send(request_id, generation_id)
    if not disposition then return end
    if disposition == "cancelled" then
      callback(nil, "Text generation cancelled")
      return
    end
    rpc.repository_generation({ operation = "cancel", request_id = request_id }, function(_, cancel_failure)
      if cancel_failure then notifications.error("Could not cancel text generation: " .. cancel_failure) end
    end)
  end
end

return M
