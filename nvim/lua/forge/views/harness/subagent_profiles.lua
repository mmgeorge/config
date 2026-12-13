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
---@field history "fork"|"fresh"
---@field history_overridden boolean
---@field effective_provider string
---@field provider_choices string[]
---@field default_provider? string provider that `default` selects for a Markdown definition
---@field model_override? {model: string, effort?: string, context_window?: string, service_tier?: string}

local owner = "subagent-profiles"
local history_help = "Fork copies finished history when a checkpoint is available on this provider. "
  .. "Otherwise the child starts fresh. Emulated forks send conversation history to the selected provider "
  .. "as a text handoff. Some context may be omitted. Fresh shares the workspace without copying history."
local request_generation = 0
local mode_option_id = "profile-mode"
local sections = {
  { scope = "user", label = "User" },
  { scope = "workspace", label = "Workspace" },
  { scope = "builtin", label = "Built-in" },
}

local function open_profiles(state, host, selected_name, selected_id, field)
  request_generation = request_generation + 1
  local request_id = request_generation
  local parent_provider = state.session.provider
  local session_id = state.session.id
  local generation = client.host_get_generation()
  local pending = false
  local mode = "global"
  local model_open = false
  ---@type ForgeAgentSource[]
  local sources = {}
  local source_error, show

  local function current()
    if request_id ~= request_generation or not state.session or state.session.id ~= session_id
      or client.host_get_generation() ~= generation then return false end
    if state.session.provider == parent_provider then return true end
    open_profiles(state, host, selected_name, selected_id, field)
    return false
  end

  local function load(result)
    mode = result.mode or "global"
    sources = result.sources or {}
    source_error = result.error ~= vim.NIL and result.error or nil
  end

  local function return_on_cancel(_, reason)
    if reason == "user" then
      vim.schedule(function() if not picker.is_open() and current() then show() end end)
    end
  end

  local function save(params, done, active)
    if not current() or pending then return end
    if params.id then params.mode = mode end
    pending = true
    client.request({ session_id = session_id, method = "agent.profile.save", params = params }, function(result, failure)
      pending = false
      if active and not active() or not active and not picker.is_open(owner) then return end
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
        if not picker.is_open(owner) or not current() or selected_id ~= source.id or field ~= "model" then return end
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
            if pending or not model_open or not current() then return false end
            save({
              id = source.id, model_provider = provider,
              model_override = config,
            }, function(saved)
              if saved then show() end
            end, function() return model_open end)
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
  local function open_choice(source, property, title, options, selected_index)
    selected_id = source.id
    local active, scope = true, mode
    picker.open({
      owner = owner .. "-" .. property, host = host,
      page_list = { {
        id = "subagent-" .. property, title = title .. " · " .. source.name, option_list = options,
        selected_index = selected_index, empty_text = "No choices available.",
      } },
      on_close = return_on_cancel,
      on_dispose = function() active = false end,
      on_confirm = function(result)
        if not active or pending or not current() or scope ~= mode or selected_id ~= source.id
          or not result.option then return false end
        local choice = result.option.value
        if property == "provider" and choice == source.provider then show()
        else
          save({ id = source.id, [property] = choice }, function() show() end, function() return active end)
        end
        return false
      end,
    })
  end

  ---@param source ForgeAgentSource
  local function open_history(source)
    open_choice(source, "history", "History", {
      { id = "fork", label = "Fork", value = "fork", detail = history_help },
      { id = "fresh", label = "Fresh", value = "fresh", detail = "Share the workspace without copying history" },
    }, source.history == "fresh" and 2 or 1)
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
    open_choice(source, "provider", "Provider", options, selected_index)
  end

  show = function(reset_selection)
    local mode_label = mode == "provider"
      and ("Provider · " .. model_options.provider_label(state.session.provider)) or "Global"
    local mode_selected = selected_id == mode_option_id or #sources == 0
    local options, selected_index = {
      {
        id = mode_option_id, label = "Profile scope", columns = { "Profile scope", mode_label, "", "" },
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
          local history = source.history == "fresh" and "Fresh" or "Fork"
          local emulated = history == "Fork" and source.effective_provider and source.effective_provider ~= parent_provider
          local columns = { label, provider, model, history }
          local column_segments = {}
          if selected then
            if field == "model" and not editable then field = "provider" end
            local column = field == "history" and 4 or field == "model" and 3 or 2
            column_segments[column] = { { columns[column], "ForgePickerSelected" } }
          end
          if emulated then
            columns[4] = history .. " (emulated)"
            column_segments[4] = column_segments[4] or { { history } }
            column_segments[4][2] = { " (emulated)", "Comment" }
          end
          options[#options + 1] = {
            id = source.id, section = section.label, label = label, value = source,
            columns = columns, column_segments = column_segments,
          }
        end
      end
    end
    local spec = {
      owner = owner, host = host,
      page_list = { {
        id = owner, title = "Subagents", subtitle = source_error,
        column_headers = { "Agent", "Provider", "Model", "History" }, option_list = options,
        highlight_selected_text = false, wrap_column = 3,
        selected_index = selected_index, empty_text = "No subagent definitions found.",
      } },
      on_change = function(context)
        local id = context.option and context.option.id
        if id == selected_id then return end
        selected_id = id
        vim.schedule(function() if picker.is_open(owner) and current() then show() end end)
      end,
      on_confirm = function(result)
        if pending or not current() or not result.option then return false end
        if result.option.id == mode_option_id then toggle_mode()
        elseif field == "history" then open_history(result.option.value)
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
        { id = "next-field", command = "next_field", label = "next field", desc = "Cycle editable fields. " .. history_help, show_hint = true, callback = function(context)
          if pending or not current() or not context.option or context.option.id == mode_option_id then return end
          selected_id = context.option.id
          if field == "provider" and model_editable(context.option.value) then field = "model"
          elseif field == "history" then field = "provider"
          else field = "history" end
          show()
        end },
        { id = "inherit-model", key = "<BS>", label = "reset field", show_hint = true,
          desc = "Clear the focused model or history override", callback = function(context)
            local source = context.option and context.option.value
            if pending or not source then return end
            if field == "history" and source.history_overridden then
              save({ id = source.id, reset_history = true }, function()
                if picker.is_open(owner) then show() end
              end)
              return
            end
            if field ~= "model" or not model_editable(source)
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

--- Open subagent settings, or open a named Markdown definition when one exists.
---@param state ForgeHarnessPresentationState
---@param host table
---@param selected_name? string
function Profiles.open(state, host, selected_name)
  open_profiles(state, host, selected_name, nil, "provider")
end

return Profiles
