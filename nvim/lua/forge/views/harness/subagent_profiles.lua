local Profiles = {}
local rpc = require("forge.rpc")
local client = require("forge.client")
local picker = require("forge.views.picker")
local model_options = require("forge.views.harness.model_options")
local notifications = require("forge.infra.notifications")

---@class ForgeAgentModelSettings
---@field model? string
---@field effort? string
---@field service_tier? string
---@field context_window? string

---@class ForgeAgentSource
---@field id string
---@field name string
---@field path? string
---@field scope "user"|"workspace"
---@field description string
---@field enabled boolean
---@field native_enabled boolean
---@field enabled_override? boolean
---@field provider string
---@field defaults ForgeAgentModelSettings
---@field effective ForgeAgentModelSettings
---@field model_override? ForgeAgentModelSettings

---@alias ForgeAgentSetting "enablement"|"model"|"effort"|"service_tier"

local owner = "subagent-profiles"
local choices_owner = owner .. "-choices"
local request_generation = 0
local sections = {
  { scope = "user", label = "User" },
  { scope = "workspace", label = "Workspace" },
}
local labels = { enablement = "Enabled", model = "Model", effort = "Effort", service_tier = "Speed" }

---@param source ForgeAgentSource
local function open_source(source)
  if type(source.path) ~= "string" then return end
  picker.close(false)
  local opened, failure = pcall(vim.api.nvim_cmd, { cmd = "tabedit", args = { source.path } }, {})
  if not opened then notifications.error(failure, "Subagents") end
end

---@param source ForgeAgentSource
---@return ForgeAgentModelSettings
local function saved_settings(source)
  local saved = {}
  if type(source.model_override) == "table" then
    for key, value in pairs(source.model_override) do
      if type(value) == "string" then saved[key] = value end
    end
  end
  return saved
end

---@param source ForgeAgentSource
---@param field ForgeAgentSetting
---@param value? string
local function model_change(source, field, value)
  local saved = saved_settings(source)
  saved[field] = value
  if vim.tbl_isempty(saved) then return { id = source.id, reset_model = true } end
  return { id = source.id, model_override = saved }
end

---@param source ForgeAgentSource
---@param field ForgeAgentSetting
local function values(source, field)
  if field == "enablement" then
    local saved = "—"
    if type(source.enabled_override) == "boolean" then saved = source.enabled_override and "On" or "Off" end
    local effective = source.enabled and "On" or "Off"
    return source.native_enabled == false and "Off" or "On", saved, effective
  end
  local native, effective = source.defaults[field], source.effective[field]
  return type(native) == "string" and native or "Default", saved_settings(source)[field] or "—",
    type(effective) == "string" and effective or "Default"
end

---@param source ForgeAgentSource
---@param field ForgeAgentSetting
local function choices(source, field, catalog, session)
  local options = { { id = "inherit", label = "Use native default" } }
  local selected = saved_settings(source)[field]
  local selected_index = 1
  local function add(value, label)
    options[#options + 1] = { id = "value-" .. value, label = label or value, value = value }
    if value == selected then selected_index = #options end
  end
  if field == "model" then
    for _, model in ipairs(model_options.choices(catalog.models)) do
      add(model.id, type(model.label) == "string" and model.label or model.id)
    end
  else
    local selected_model = source.effective.model
    if type(selected_model) ~= "string" then selected_model = session.resolved_model or session.model end
    local model = model_options.find(catalog.models, selected_model or "default")
    local available = field == "effort" and model_options.reasoning_choices(model)
      or model_options.speeds(model, catalog.capability or {})
    for _, value in ipairs(available) do add(value) end
  end
  return options, selected_index
end

--- Edit the current provider's native agents, or visit a named source directly.
---@param state ForgeHarnessPresentationState
---@param host {window_list: integer[], control_win: integer}
---@param selected_name? string
function Profiles.open(state, host, selected_name)
  request_generation = request_generation + 1
  local request_id = request_generation
  local provider, session_id = state.session.provider, state.session.id
  local generation = client.host_get_generation()
  local pending = false
  local selected_id, snapshot, show
  ---@type ForgeAgentSetting
  local field = "model"

  local function current()
    if request_id ~= request_generation or not state.session or state.session.id ~= session_id
      or client.host_get_generation() ~= generation then return false end
    if state.session.provider == provider then return true end
    Profiles.open(state, host)
    return false
  end

  local function save(params, origin)
    if pending or not current() then return end
    pending = true
    rpc.agent_profile_save(session_id, params, function(result, failure)
      pending = false
      if not (picker.is_open(origin) or picker.is_open(owner)) or not current() then return end
      if failure then notifications.error(failure, "Subagents") return end
      snapshot = result
      show()
    end)
  end

  ---@param source ForgeAgentSource
  local function open_choices(source)
    local requested = field
    pending = true
    rpc.active.agent_model_list(session_id, { provider = provider }, function(catalog, failure)
      pending = false
      if not picker.is_open(owner) or not current() or selected_id ~= source.id or requested ~= field then return end
      if failure then notifications.error(failure, "Subagents") return end
      local options, index = choices(source, field, catalog, state.session)
      picker.open({
        owner = choices_owner, host = host,
        page_list = { {
          id = choices_owner, title = labels[field] .. " · " .. source.name,
          option_list = options, selected_index = index,
        } },
        on_close = function(_, reason)
          if reason == "user" then
            vim.schedule(function() if not picker.is_open() and current() then show() end end)
          end
        end,
        on_confirm = function(result)
          if result.option then save(model_change(source, field, result.option.value), choices_owner) end
          return false
        end,
      })
    end)
  end

  local function toggle(context)
    local source = context.option and context.option.value
    if source and snapshot.capabilities.enablement then
      save({ id = source.id, enabled = not source.enabled }, owner)
    end
  end

  local function reset(context)
    local source = context.option and context.option.value
    if not source then return end
    if field == "enablement" then
      if type(source.enabled_override) == "boolean" then save({ id = source.id, reset_enabled = true }, owner) end
    elseif saved_settings(source)[field] then
      save(model_change(source, field), owner)
    end
  end

  show = function()
    local capabilities = snapshot.capabilities
    local fields = {}
    for _, key in ipairs({ "enablement", "model", "effort", "service_tier" }) do
      if capabilities[key] then fields[#fields + 1] = key end
    end
    if not capabilities[field] then field = fields[1] or "model" end
    local options, selected_index = {}, 1
    for _, section in ipairs(sections) do
      for _, source in ipairs(snapshot.sources) do
        if source.scope == section.scope then
          if selected_id == source.id then selected_index = #options + 1 end
          local label = (source.enabled and "● " or "○ ") .. source.name
          local native, saved, effective = values(source, field)
          options[#options + 1] = {
            id = source.id, section = section.label, label = label, value = source,
            columns = { label, native, saved, effective },
          }
        end
      end
    end
    local actions = {}
    if capabilities.enablement then
      actions[#actions + 1] = { id = "toggle-agent", command = "toggle_field", label = "toggle",
        desc = "Toggle agent enablement", show_hint = true, callback = toggle }
    end
    if #fields > 1 then
      actions[#actions + 1] = { id = "next-field", command = "next_field", label = "next field",
        desc = "Cycle supported agent settings", show_hint = true, callback = function()
          if pending or not current() then return end
          field = model_options.cycle(fields, field, 1) or field
          show()
        end }
    end
    if #fields > 0 then
      actions[#actions + 1] = { id = "reset", key = "<BS>", label = "reset field", show_hint = true,
        desc = "Clear this setting and use the native default", callback = reset }
    end
    actions[#actions + 1] = { id = "open-source", key = ".", label = "open file", show_hint = "after_help",
      desc = "Open the native agent definition", callback = function(context)
        if context.option then open_source(context.option.value) end
      end }
    local spec = {
      owner = owner, host = host,
      page_list = { {
        id = owner, title = "Subagents · " .. model_options.provider_label(provider) .. " · " .. labels[field],
        subtitle = type(snapshot.error) == "string" and snapshot.error or nil,
        column_headers = { "Agent", "Native", "Saved", "Effective" }, option_list = options,
        selected_index = selected_index,
        empty_text = capabilities.discovery and "No native agents found." or "Agent discovery is unavailable.",
      } },
      on_change = function(context) selected_id = context.option and context.option.id end,
      on_confirm = function(result)
        if pending or not current() or not result.option then return false end
        selected_id = result.option.id
        if field == "enablement" then toggle(result)
        elseif capabilities[field] then open_choices(result.option.value)
        else open_source(result.option.value) end
        return false
      end,
      action_list = actions,
    }
    if picker.is_open(owner) then picker.update(spec) else picker.open(spec) end
  end

  rpc.agent_profile_get(session_id, {}, function(result, failure)
    if not current() then return end
    if failure then notifications.error(failure, "Subagents") return end
    snapshot = result
    if selected_name then
      for index = #snapshot.sources, 1, -1 do
        local source = snapshot.sources[index]
        if source.name == selected_name then
          if type(source.path) == "string" then open_source(source) return end
          selected_id = source.id
          break
        end
      end
      if not selected_id then
        notifications.error("Unknown subagent " .. selected_name, "Subagents")
        return
      end
    end
    show()
  end)
end

return Profiles
