local rpc = require("forge.rpc")
local session = require("forge.session")
local model_options = require("forge.views.harness.model_options")

local M = {}

---@class ForgeProviderCatalogEntry
---@field value table[]?
---@field callback_list (fun(value: table[]?, error: string?))[]

---@type table<string, ForgeProviderCatalogEntry>
local skill_cache = {}
---@type table<string, ForgeProviderCatalogEntry>
local mcp_cache = {}
---@type table<string, ForgeProviderCatalogEntry>
local model_cache = {}
---The latest model catalog each provider returned, which labels a view's model while that view's
---own catalog loads. A model's label belongs to its provider, so another session's catalog names it.
---@type table<string, table[]>
local latest_model_list_by_provider = {}

---@param harness? table
---@return string
local function cache_key(harness)
  harness = harness or session.harness
  local provider_session = harness.session or {}
  return table.concat({
    provider_session.provider or "active",
    provider_session.workspace or "",
    provider_session.id or "",
  }, "\0")
end

---@param cache table<string, ForgeProviderCatalogEntry>
---@param method function
---@param force boolean?
---@param callback fun(value: table[]?, error: string?)
---@param owner? ForgeHarnessPresentationState
local function request_catalog(cache, method, force, callback, owner)
  owner = owner or session.harness
  local owner_session_id = owner.session and owner.session.id
  local key = cache_key(owner)
  local entry = cache[key]
  if not entry or force then
    entry = { value = nil, callback_list = {} }
    cache[key] = entry
  end
  if entry.value then
    callback(vim.deepcopy(entry.value), nil)
    return
  end
  entry.callback_list[#entry.callback_list + 1] = callback
  if #entry.callback_list > 1 then return end
  method(owner_session_id, {}, function(value, request_error)
    local callback_list = entry.callback_list
    entry.callback_list = {}
    if not request_error then entry.value = type(value) == "table" and value or {} end
    for _, pending_callback in ipairs(callback_list) do
      pending_callback(entry.value and vim.deepcopy(entry.value) or nil, request_error)
    end
  end)
end

---@param force boolean?
---@param callback fun(value: table[]?, error: string?)
---@param owner? ForgeHarnessPresentationState
function M.skills(force, callback, owner)
  request_catalog(skill_cache, rpc.active.provider_skill_list, force, callback, owner)
end

---@param force boolean?
---@param callback fun(value: table[]?, error: string?)
function M.mcp(force, callback, owner)
  request_catalog(mcp_cache, rpc.active.provider_mcp_list, force, callback, owner)
end

---Read the next conversation's choices independently of the open binding.
function M.mcp_defaults(provider, workspace, callback)
  rpc.settings_get(nil, { provider = provider, workspace = workspace }, function(snapshot, failure)
    if failure then callback(nil, failure) return end
    local rows = {}
    for _, server in ipairs(snapshot.catalog.mcp) do
      local enabled = snapshot.desired.mcp[server.id]
      if enabled == nil then enabled = server.enabled end
      rows[#rows + 1] = {
        resource_id = server.id, scope = server.scope, name = server.name,
        transport = server.transport, enabled = enabled,
      }
    end
    callback(rows)
  end)
end

---@param force boolean?
---@param callback fun(value: table[]?, error: string?)
---@param owner? ForgeHarnessPresentationState The source session for a view outside the Harness transcript.
function M.models(force, callback, owner)
  local state = owner or session.harness
  local provider = state.session and state.session.provider
  local revision = state.model_catalog_revision
  local function refresh_winbar()
    if state == session.harness then require("forge.views.harness.controller").refresh_winbar() end
  end
  local function deliver(value, failure)
    if failure then callback(nil, failure) return end
    local models = vim.deepcopy(value or {})
    local active = state.session or {}
    local active_model = model_options.find(models, active.model)
    local context_size = active.context_usage and tonumber(active.context_usage.size)
    for _, model in ipairs(models) do
      if model == active_model then
        if active.effort then model.selected_reasoning = model_options.thinking(model, active.effort) end
        if active.context_window ~= nil then model.selected_context_window = active.context_window end
      end
      if context_size and context_size > 0 and model == active_model then
        local context_id = active.context_window or model.default_context_window or "default"
        ---@type {id: string, token_limit: integer?}?
        local active_context
        for _, context in ipairs(model.context_window or {}) do
          if context.id == context_id then active_context = context break end
        end
        if active_context then active_context.token_limit = context_size
        else model.observed_context_token_limit = context_size end
      end
    end
    callback(models, nil)
  end
  if not force and provider == state.model_provider and type(state.model_list) == "table"
    and not state.model_list_provisional then
    deliver(state.model_list, nil)
    return
  end
  local latest = provider and latest_model_list_by_provider[provider]
  if latest and state.model_provider ~= provider then
    -- A provider switch leaves the winbar naming the previous provider's catalog; it names the
    -- model from this provider's latest catalog at once instead of by its raw id.
    state.model_provider, state.model_list, state.model_list_provisional = provider, vim.deepcopy(latest), true
    refresh_winbar()
  end
  local key = cache_key(state)
  request_catalog(model_cache, rpc.active.provider_model_list, force, function(value, failure)
    if (not owner and state ~= session.harness) or key ~= cache_key(state) then return end
    if revision ~= state.model_catalog_revision then
      M.models(false, callback, owner)
      return
    end
    if not failure then
      if provider then latest_model_list_by_provider[provider] = vim.deepcopy(value or {}) end
      state.model_provider, state.model_list, state.model_list_provisional = provider, vim.deepcopy(value or {}), nil
      -- The winbar names the session's model by its catalog label, so it must redraw once the
      -- catalog arrives instead of keeping the raw selection id such as `opus`.
      refresh_winbar()
    end
    deliver(value, failure)
  end, state)
end

---Keep the last labels visible while the next request samples the new native catalog.
---@param state table
function M.invalidate_models(state)
  model_cache[cache_key(state)] = nil
  state.model_catalog_revision = (state.model_catalog_revision or 0) + 1
  state.model_list_provisional = true
end

local function mutate(method, cache, name, enabled, callback, resource_id, scope, owner)
  local active = (owner or session.harness).session
  local owner_session_id = active and active.id
  local key = cache_key(owner)
  method(owner_session_id, { name = name, enabled = enabled, resource_id = resource_id, scope = scope }, function(result, failure)
    cache[key] = nil
    callback(result, failure)
  end)
end

---@param name string
---@param enabled boolean
---@param callback fun(result: table?, error: string?)
---@param resource_id string?
---@param scope ForgeResourceScope?
function M.set_skill_enabled(name, enabled, callback, resource_id, scope, owner)
  mutate(rpc.settings_skill_set_enabled, skill_cache, name, enabled, callback, resource_id, scope, owner)
end

---@param name string
---@param enabled boolean
---@param callback fun(result: table?, error: string?)
---@param resource_id string?
---@param scope ForgeResourceScope?
function M.set_mcp_enabled(name, enabled, callback, resource_id, scope, owner)
  mutate(rpc.settings_mcp_set_enabled, mcp_cache, name, enabled, callback, resource_id, scope, owner)
end

---Edit the next binding's settings without addressing the current provider session.
---@param kind "skill"|"mcp"
---@param provider string
---@param workspace string
---@param resource table
---@param enabled boolean
---@param callback fun(result: table?, error: string?)
function M.set_resource_default(kind, provider, workspace, resource, enabled, callback)
  local set_enabled = kind == "skill" and rpc.settings_skill_set_enabled or rpc.settings_mcp_set_enabled
  set_enabled(nil, {
    workspace = workspace, name = resource.name, enabled = enabled, resource_id = resource.resource_id,
    scope = resource.scope, provider = provider,
  }, callback)
end

function M.clear()
  skill_cache = {}
  mcp_cache = {}
  model_cache = {}
  latest_model_list_by_provider = {}
end

return M
