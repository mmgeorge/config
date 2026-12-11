local Profiles = {}
local client = require("forge.client")
local picker = require("forge.views.picker")
local model_picker = require("forge.views.harness.model_picker")
local model_options = require("forge.views.harness.model_options")
local notifications = require("forge.infra.notifications")

---@class ForgeAgentSource
---@field id string
---@field name string
---@field path? string
---@field scope "builtin"|"user"|"workspace"
---@field enabled boolean
---@field provider string `inherit`, `default`, or a provider ID
---@field provider_choices string[]
---@field default_provider? string provider that `default` selects for a Markdown definition
---@field model_override? {model: string, effort?: string, context_window?: string, service_tier?: string}

local owner = "subagent-profiles"
local mode_option_id = "profile-mode"
local sections = {
  { scope = "user", label = "User" },
  { scope = "workspace", label = "Workspace" },
  { scope = "builtin", label = "Built-in" },
}

--- Open subagent settings, or open a named Markdown definition when one exists.
---@param state ForgeHarnessPresentationState
---@param host table
---@param selected_name? string
function Profiles.open(state, host, selected_name)
  local session_id = state.session.id
  local generation = client.host_get_generation()
  local field, selected_id = "provider", nil
  local pending = false
  local mode = "global"
  local model_open = false
  ---@type ForgeAgentSource[]
  local sources = {}
  local source_error, show

  local function current()
    return state.session and state.session.id == session_id and client.host_get_generation() == generation
  end

  local function load(result)
    mode = result.mode or "global"
    sources = result.sources or {}
    source_error = result.error ~= vim.NIL and result.error or nil
  end

  local function return_on_cancel(_, reason)
    if reason == "user" then
      vim.schedule(function() if current() and not picker.is_open() then show() end end)
    end
  end

  local function save(params, done)
    if params.id then params.mode = mode end
    pending = true
    client.request({ session_id = session_id, method = "agent.profile.save", params = params }, function(result, failure)
      pending = false
      if not current() then return end
      if failure then notifications.error(failure, "Subagents") else load(result) end
      done(not failure)
    end)
  end

  local function toggle_mode()
    if pending or not current() then return end
    save({ set_mode = mode == "global" and "provider" or "global" }, function(saved)
      if saved and picker.is_open(owner) then show() end
    end)
  end

  --- Inherit and Default supply the whole model selection, so only a named provider takes a model.
  ---@param source ForgeAgentSource
  local function model_editable(source)
    return source.provider ~= "inherit" and source.provider ~= "default"
  end

  ---@param source ForgeAgentSource
  local function provider_label(source)
    if source.provider == "inherit" then return "Inherit" end
    if source.provider == "default" then
      return source.default_provider and ("Default · " .. source.default_provider) or "Default"
    end
    return source.provider
  end

  ---@param source ForgeAgentSource
  local function open_model(source)
    local provider = source.provider
    selected_id = source.id
    pending = true
    client.request({ session_id = session_id, method = "session.active.agent.model.list", params = { provider = provider } },
      function(catalog, failure)
        pending = false
        if not current() or not picker.is_open(owner) or selected_id ~= source.id or field ~= "model" then return end
        if failure then notifications.error(failure, "Subagents") return end
        local override = type(source.model_override) == "table" and source.model_override or nil
        local models = vim.deepcopy(catalog.models)
        if override then
          local model = model_options.find(models, override.model)
          if model then
            model.selected_reasoning = override.effort
            model.selected_context_window = override.context_window
          end
        end
        model_open = true
        model_picker.open({
          host = host, provider = provider, model_list = models, capability = catalog.capability,
          is_current = current, current_model = override and override.model,
          current_speed = override and override.service_tier,
          on_dispose = function() model_open = false end,
          on_close = return_on_cancel,
          on_confirm = function(config)
            if pending then return false end
            save({
              id = source.id, model_provider = provider,
              model_override = config,
            }, function(saved)
              if not saved or not model_open then return end
              show()
            end)
            return false
          end,
        })
      end)
  end

  ---@param source ForgeAgentSource
  local function open_source(source)
    if type(source.path) ~= "string" then return end
    picker.close(false)
    local opened, failure = pcall(vim.api.nvim_cmd, { cmd = "tabedit", args = { source.path } }, {})
    if not opened then notifications.error(failure, "Subagents") end
  end

  ---@param source ForgeAgentSource
  local function open_provider(source)
    selected_id = source.id
    local options, selected_index = {}, 1
    local provider_map = client.provider_map()
    for index, provider in ipairs(source.provider_choices) do
      local descriptor = provider_map[provider]
      local label, detail
      if provider == "inherit" then
        label, detail = "Inherit", "Use the parent session's provider and model"
      elseif provider == "default" then
        label = "Default"
        detail = "Use the definition's provider and model settings"
          .. (source.default_provider and (" (" .. source.default_provider .. ")") or "")
      else
        label, detail = model_options.provider_label(provider), descriptor and descriptor.detail
      end
      options[index] = { id = provider, label = label, detail = detail, value = provider }
      if provider == source.provider then selected_index = index end
    end
    local provider_open = true
    picker.open({
      owner = owner .. "-provider", host = host,
      page_list = { {
        id = "subagent-provider", title = "Provider · " .. source.name, option_list = options,
        selected_index = selected_index, empty_text = "No providers available.",
      } },
      on_close = return_on_cancel,
      on_dispose = function() provider_open = false end,
      on_confirm = function(result)
        if pending or not current() or not result.option then return false end
        local provider = result.option.value
        if provider == source.provider then show()
        else
          save({ id = source.id, provider = provider }, function(saved)
            if saved and provider_open then show() end
          end)
        end
        return false
      end,
    })
  end

  show = function(reset_selection)
    local mode_label = mode == "provider"
      and ("Provider · " .. model_options.provider_label(state.session.provider)) or "Global"
    local mode_selected = selected_id == mode_option_id or #sources == 0
    local options, selected_index = {
      {
        id = mode_option_id, label = "Profile scope", columns = { "Profile scope", mode_label, "" },
        column_segments = mode_selected and { [2] = { { mode_label, "ForgePickerSelected" } } } or nil,
      },
    }, 1
    for _, section in ipairs(sections) do
      for _, source in ipairs(sources) do
        if source.scope == section.scope then
          local selected = selected_id == source.id or (not selected_id and #options == 1)
          if selected then selected_index = #options + 1 end
          local label = (source.enabled and "● " or "○ ") .. source.name
          local provider = provider_label(source)
          local editable = model_editable(source)
          local override = editable and type(source.model_override) == "table" and source.model_override or nil
          local model = not editable and "—" or override and override.model or "Default"
          if override then
            local settings = { model }
            for _, key in ipairs({ "effort", "context_window", "service_tier" }) do
              local value = override[key]
              if type(value) == "string" then settings[#settings + 1] = value end
            end
            model = table.concat(settings, " · ")
          end
          local column_segments
          if selected then
            local on_model = field == "model" and editable
            local column = on_model and 3 or 2
            local value = on_model and model or provider
            column_segments = { [column] = { { value, "ForgePickerSelected" } } }
          end
          options[#options + 1] = {
            id = source.id, section = section.label, label = label, value = source,
            columns = { label, provider, model }, column_segments = column_segments,
          }
        end
      end
    end
    local spec = {
      owner = owner, host = host,
      page_list = { {
        id = owner, title = "Subagents", subtitle = source_error,
        column_headers = { "Agent", "Provider", "Model" }, option_list = options,
        highlight_selected_text = false,
        selected_index = selected_index, empty_text = "No subagent definitions found.",
      } },
      on_change = function(context)
        local id = context.option and context.option.id
        if id == selected_id then return end
        selected_id = id
        vim.schedule(function() if current() and picker.is_open(owner) then show() end end)
      end,
      on_confirm = function(result)
        if pending or not result.option then return false end
        if result.option.id == mode_option_id then toggle_mode()
        elseif field == "model" and model_editable(result.option.value) then open_model(result.option.value)
        else open_provider(result.option.value) end
        return false
      end,
      action_list = {
        { id = "toggle-agent", command = "toggle_field", label = "toggle", desc = "Switch scope or toggle agent enablement",
          show_hint = true, callback = function(context)
            if context.option and context.option.id == mode_option_id then toggle_mode() return end
            local source = context.option and context.option.value
            if pending or not source then return end
            save({ id = source.id, enabled = not source.enabled }, function()
              if picker.is_open(owner) then show() end
            end)
          end },
        { id = "next-field", command = "next_field", label = "next field", show_hint = true, callback = function(context)
          if pending or not context.option or context.option.id == mode_option_id then return end
          selected_id = context.option.id
          field = field == "provider" and "model" or "provider"
          show()
        end },
        { id = "inherit-model", key = "<BS>", label = "inherit model", show_hint = true,
          desc = "Clear the entire model override for the selected agent and provider", callback = function(context)
            local source = context.option and context.option.value
            if pending or field ~= "model" or not source or not model_editable(source)
              or type(source.model_override) ~= "table" then return end
            save({ id = source.id, model_provider = source.provider, model_override = vim.NIL }, function()
              if picker.is_open(owner) then show() end
            end)
          end },
        { id = "open-source", key = ".", label = "open file", desc = "Open the agent’s Markdown definition",
          show_hint = "after_help", callback = function(context)
            if context.option and context.option.id ~= mode_option_id then open_source(context.option.value) end
          end },
      },
    }
    if not reset_selection and picker.is_open(owner) then picker.update(spec) else picker.open(spec) end
  end

  client.request({ session_id = session_id, method = "agent.profile.get", params = {} }, function(result, failure)
    if not current() then return end
    if failure then notifications.error(failure, "Subagents") return end
    load(result)
    if selected_name then
      for index = #sources, 1, -1 do
        local source = sources[index]
        if source.name == selected_name then
          if type(source.path) == "string" then open_source(source) return end
          selected_id = source.id
          break
        end
      end
      if not selected_id then
        notifications.error("Unknown subagent: " .. selected_name, "Subagents")
        return
      end
    end
    show(selected_id ~= nil)
  end)
end

return Profiles
