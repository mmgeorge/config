local rpc = require("forge.rpc")
local M = {}
local config = require("forge.infra.config")
local notifications = require("forge.infra.notifications")

local sequence = 0
local scope_list = { "global", "user", "workspace" }
local scope_label = { global = "Global", user = "User", workspace = "Workspace", default = "Default" }
local field_paths = {
  ["auto-compact"] = { "auto_compaction", "enabled" },
  ["compact-threshold"] = { "auto_compaction", "threshold_tokens" },
  ["readable-directories"] = { "access", "readable_directory" },
  ["writable-directories"] = { "access", "writable_directory" },
  ["sandbox"] = { "access", "sandbox" },
  ["isolation-mode"] = { "access", "isolation_mode" },
  ["tree-sitter-diff"] = { "tree_sitter_diff" },
}

local function present(value)
  if value == vim.NIL then return nil end
  if type(value) ~= "table" then return value end
  local result = setmetatable({}, getmetatable(value))
  for key, field in pairs(value) do result[key] = present(field) end
  return result
end

local function get(layer, path)
  local value = layer
  for _, key in ipairs(path) do
    if type(value) ~= "table" then return nil end
    value = value[key]
  end
  return value
end

local function unset(layer, path, index)
  local key = path[index]
  if index == #path then layer[key] = nil return end
  if type(layer[key]) ~= "table" then return end
  unset(layer[key], path, index + 1)
  if not next(layer[key]) then layer[key] = nil end
end

local function display(value)
  if value == nil then return "—" end
  if type(value) == "boolean" then return value and "Enabled" or "Disabled" end
  if type(value) ~= "table" then return tostring(value) end
  return vim.inspect(value, { newline = " ", indent = "" })
end

local function inheritance_unit(path)
  if path[1] == "access" or path[1] == "auto_compaction" then return { path[1] } end
  if path[3] == "ask_model" or path[3] == "auto_compaction" then return vim.list_slice(path, 1, 3) end
  if path[3] == "models" then return vim.list_slice(path, 1, 4) end
  return path
end

local function field_path(id, provider, selected)
  if field_paths[id] then return field_paths[id] end
  if vim.startswith(id, "ask-") then
    local path = { "provider_settings", provider, "ask_model" }
    local field = ({ model = "model", thinking = "effort", speed = "service_tier" })[id:sub(5)]
    if field then path[#path + 1] = field end
    return path
  end
  local purpose, field = id:match("^(%a+)%-(%a+)$")
  if purpose == "commit" or purpose == "background" then
    local path = { "provider_settings", purpose }
    if field == "provider" then return { path[1], purpose, "provider" } end
    if field == "compact" or field == "threshold" then
      return { path[1], purpose, "auto_compaction", field == "compact" and "enabled" or "threshold_tokens" }
    end
    local model_key = ({ model = "model", thinking = "thinking", speed = "service_tier" })[field]
    if selected and model_key then return { path[1], purpose, "models", selected, model_key } end
    return path
  end
  local feature_provider, feature_id = id:match("^([^.]+)%.(.+)$")
  if feature_provider then return { "provider_settings", feature_provider, "features", feature_id } end
  return { ({ ["token-usage"] = "show_token_usage", ["context-growth"] = "show_context_growth",
    ["transcript-guides"] = "show_transcript_guides", ["exchange-timestamps"] = "show_exchange_timestamps",
    ["sticky-prompt"] = "show_sticky_prompt" })[id] or id:gsub("-", "_") }
end

local function default_settings(provider, workspace, source)
  local harness = config.options.harness
  local active = source and source.session or {}
  return {
    provider = provider, workspace = workspace, model = active.model or harness.model or "default",
    effort = active.effort or harness.effort or "default", service_tier = active.service_tier or "default",
    status_thoughts = true, show_token_usage = true, show_context_growth = false,
    show_transcript_guides = true, show_exchange_timestamps = true, show_sticky_prompt = true,
    auto_scroll_timeline = true,
    session_tools = true, subagent_tools = true, lsp_tools = true,
    logging = config.options.log_level, shell = "system", approval_timeout = { amount = 10, unit = "m" }, tool_timeout = { amount = 10, unit = "m" },
    access = require("forge.views.harness.access").policy({}), branch_prefix = config.options.branch_prefix or "",
    tree_sitter_diff = true, diff_delimiters = true, diff_extractions = true, hide_rename_references = false,
    auto_compaction = { enabled = false, threshold_tokens = 128000 },
  }
end

--- Edit explicit preferences without creating or resuming a Harness session.
---@param host table
---@param source? {workspace: string, provider?: string, session?: table, state?: ForgeHarnessPresentationState, on_model_change?: fun()}
---@param resume_state? ForgePickerResumeState
function M.open(host, source, resume_state)
  sequence = sequence + 1
  local owner = sequence
  local provider = source and source.provider or config.options.harness.provider
  local workspace = source and source.workspace or vim.fn.getcwd()
  local function current()
    return owner == sequence and vim.api.nvim_win_is_valid(host.control_win)
  end
  local function focused()
    return current() and vim.api.nvim_win_get_tabpage(host.control_win) == vim.api.nvim_get_current_tabpage()
  end
  local function read(callback)
    rpc.settings_get(nil, { provider = provider, workspace = workspace },
      function(result, failure)
        if current() then callback(present(result), failure) end
      end)
  end
  read(function(snapshot, failure)
    if not focused() then return end
    if failure then notifications.error(failure, "ForgeConfig") return end
    provider = snapshot.selected_provider or provider or config.options.harness.provider
    local defaults = default_settings(provider, workspace, source)
    ---@class ForgeScopedSettingsState
    local state = { source = source and source.state, capability = (config.options.harness.providers[provider] or {}).capability or {} }
    local scope = resume_state and resume_state.page_id or "global"
    ---@class ForgeScopedSettings
    local target = { current = current, focused = focused, scope = function() return scope end, workspace = workspace,
      scope_list = scope_list, scope_label = scope_label }
    local function sync()
      local selected = vim.tbl_extend("force", defaults, snapshot.resolved[scope])
      selected.ask_model = get(selected, { "provider_settings", provider, "ask_model" }) or {}
      state.session, state.ask_model = selected, selected.ask_model
    end
    target.select_scope = function(value)
      scope = value
      sync()
    end
    target.models = function(selected_provider, callback)
      rpc.settings_get(nil, { provider = selected_provider, workspace = workspace, include_models = true },
        function(result, model_failure)
          local catalog = result and result.model_catalog
          if not model_failure and (type(catalog) ~= "table" or type(catalog.models) ~= "table") then
            model_failure = "Invalid model catalog for " .. selected_provider
          end
          callback(catalog, model_failure)
        end)
    end
    target.refresh = function(callback)
      read(function(result, read_failure)
        if read_failure then notifications.error(read_failure, "ForgeConfig")
        else snapshot = result sync() end
        callback(not read_failure)
      end)
    end
    local saving = false
    local function write(selected_scope, edit, completed)
      local desired = vim.deepcopy(snapshot.layers[selected_scope] or vim.empty_dict())
      local previous = snapshot.layers[selected_scope]
      edit(desired)
      if not next(desired) then desired = vim.empty_dict() end
      rpc.settings_update(nil, { scope = selected_scope, provider = provider, workspace = workspace,
        expected_revision = snapshot.revision, desired = desired }, function(_, save_failure)
        if not current() then return end
        if save_failure then notifications.error(save_failure, "ForgeConfig") end
        local function finish(loaded)
          saving = false
          if loaded and not save_failure and source and source.on_model_change then source.on_model_change() end
          completed(not save_failure and loaded)
        end
        -- Refresh the session's running values separately from the defaults shown in this scope.
        if not save_failure and state.source and state.source.presentation then
          for _, key in ipairs({ "auto_scroll_timeline", "access", "subagent_tools", "lsp_tools", "session_tools" }) do
            if not vim.deep_equal(previous[key], desired[key]) then
              require("forge.views.harness.controller").synchronize_state(function() target.refresh(finish) end, state.source)
              return
            end
          end
        end
        target.refresh(finish)
      end)
    end
    local function save(edit, completed)
      if saving then completed(false) return end
      saving = true
      local selected_scope = scope
      -- A text editor can change the layer without advancing the host revision.
      read(function(latest, failure)
        if failure or not vim.deep_equal(latest.layers[selected_scope], snapshot.layers[selected_scope]) then
          saving = false
          notifications.error(failure or "Settings changed on disk. Review the new values and retry.", "ForgeConfig")
          if not failure then
            snapshot = latest
            sync()
          end
          completed(false)
          return
        end
        write(selected_scope, edit, completed)
      end)
    end
    target.configure = function(params, completed)
      save(function(layer)
        if params.ask_model then
          layer.provider_settings = layer.provider_settings or {}
          layer.provider_settings[provider] = layer.provider_settings[provider] or {}
          layer.provider_settings[provider].ask_model = params.ask_model
        else
          for key, value in pairs(params) do
            if key == "access" then
              value = vim.tbl_extend("force", {}, value)
              value.read_access = nil
              value.write_access = layer.access and layer.access.write_access == "off" and "off" or nil
            end
            layer[key] = value
          end
        end
      end, completed)
    end
    target.feature = function(id, value, completed)
      local _, feature_provider, _, feature_id = unpack(field_path(id, provider))
      save(function(layer)
        layer.provider_settings = layer.provider_settings or {}
        local settings = layer.provider_settings[feature_provider] or {}
        settings.features = settings.features or {}
        settings.features[feature_id] = value
        layer.provider_settings[feature_provider] = settings
      end, completed)
    end
    target.annotation = function(field, selected_provider)
      local path = field_path(field.id, provider, selected_provider)
      local unit = inheritance_unit(path)
      local values = { default = get(defaults, path) }
      if values.default == nil then values.default = field.default end
      for _, layer in ipairs(scope_list) do values[layer] = get(snapshot.layers[layer], path) end
      local inherited, effective = "default", "default"
      local deeper = false
      for _, layer in ipairs(scope_list) do
        if get(snapshot.layers[layer], unit) ~= nil then
          effective = layer
          if layer == scope then inherited = layer
          elseif not deeper then inherited = layer end
        end
        if layer == scope then deeper = true end
      end
      if inherited == "default" and values.default == nil then values.default = field.value end
      if effective ~= inherited then field.suffix = (field.suffix or "") .. " (overridden)"
      elseif inherited ~= scope and inherited ~= "default" then
        field.suffix = (field.suffix or "") .. " (" .. inherited .. ")"
      end
      field.muted = field.muted or inherited ~= scope
      local description = field.description or ""
      local statuses = state.source and state.source.permission_state
      local status = statuses and statuses[field.id:gsub("-", "_")]
      if status then
        description = "Current session · " .. require("forge.views.harness.permissions").details(status) .. "\n" .. description
        if status.pending_restart then field.suffix = (field.suffix or "") .. " (restart pending)" end
      end
      if #unit < #path then description = description .. " This value inherits and unsets with its group." end
      field.description = description .. ("\n\nDefault  %s\nGlobal  %s\nUser  %s\nWorkspace  %s")
        :format(display(values.default), display(values.global), display(values.user), display(values.workspace))
      local selected = get(snapshot.resolved[scope], path)
      if selected == nil then return values.default end
      return selected
    end
    target.unset = function(id, selected_provider, completed)
      local path = inheritance_unit(field_path(id, provider, selected_provider))
      if get(snapshot.layers[scope], path) == nil then return false end
      save(function(layer) unset(layer, path, 1) end, completed)
      return true
    end
    sync()
    require("forge.views.harness.settings").open_scoped(state, host, resume_state, target)
  end)
end

return M
