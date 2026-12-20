local control_keys = require("forge.shared.command_specs").controls
local Profiles = {}
local rpc = require("forge.rpc")
local client = require("forge.client")
local picker = require("forge.views.picker")
local model_picker = require("forge.views.harness.model_picker")
local model_options = require("forge.views.harness.model_options")
local notifications = require("forge.infra.notifications")

---@class ForgeAgentSource
---@field id string
---@field name string
---@field path? string
---@field description? string
---@field enabled? boolean
---@field capabilities? {model:boolean, model_ids?:string[], effort:boolean, enablement:boolean}
---@field defaults? {model?:string, effort?:string, enabled?:boolean}
---@field overrides? {model?:string, effort?:string, enabled?:boolean}
---@field applied? {model?:string, effort?:string, enabled?:boolean}
---@field pending? boolean

local function preference(values, key)
  if type(values) ~= "table" then return end
  local value = values[key]
  if type(value) == "string" or type(value) == "boolean" then return value end
end

local function default_value(source, key)
  local value = preference(source.defaults, key)
  if key == "enabled" and value == nil then return preference(source, key) end
  return value
end

local function setting(source, key)
  local saved = preference(source.overrides, key)
  if saved ~= nil then return saved, true end
  return default_value(source, key), false
end

local function display(value)
  if type(value) == "boolean" then return value and "Enabled" or "Disabled" end
  return type(value) == "string" and value or "Provider default"
end

local owner = "subagent-profiles"
local request_generation = 0

local function has_path(source)
  return type(source.path) == "string" and source.path ~= ""
end

local function open_source(source)
  if not has_path(source) then
    notifications.warn("The provider did not report a source file for " .. source.name, "Subagents")
    return
  end
  if picker.is_open(owner) then picker.close(false) end
  local opened, failure = pcall(vim.api.nvim_cmd, { cmd = "tabedit", args = { source.path } }, {})
  if not opened then notifications.error(failure, "Subagents") end
end

--- Show only definitions reported by the active provider, including agents without a file.
---@param state ForgeHarnessPresentationState
---@param host {window_list: integer[], control_win: integer}
---@param selected_name? string
function Profiles.open(state, host, selected_name)
  request_generation = request_generation + 1
  local request_id = request_generation
  local session = assert(state.session)
  local provider, session_id, epoch = session.provider, session.id, state.runtime_epoch
  if provider == "antigravity" then
    notifications.warn("Agent configuration is unavailable for this provider.", "Subagents")
    return
  end
  local generation = client.host_get_generation()
  local busy, model_open = false, false
  local function current()
    return not state.switching_provider and request_id == request_generation
      and state.runtime_epoch == epoch and state.session and state.session.id == session_id
      and client.host_get_generation() == generation and state.session.provider == provider
  end

  local function show(page, confirm, visit, actions)
    local spec = {
      owner = owner, host = host, page_list = { page },
      action_list = actions or {},
      on_confirm = function(result)
        if current() and not busy then confirm(result.option.value) end
        return false
      end,
    }
    if visit then
      spec.action_list[#spec.action_list + 1] = {
        id = "open-source", key = control_keys.open_source, label = "open file", show_hint = "after_search",
        desc = "Open the reported agent source", callback = visit,
      }
    end
    if picker.is_open(owner) then picker.update(spec) else picker.open(spec) end
  end

  local list
  local function save(source, field, value)
    if busy or not current() then return end
    busy = true
    rpc.agent_profile_save(session_id, {
      reported = true, id = source.id, field = field, value = value,
    }, function(result, failure)
      busy = false
      if not current() or not (model_open or picker.is_open(owner)) then return end
      if failure or not result then
        notifications.error(failure or "No agent settings returned.", "Subagents")
        return
      end
      if type(result.error) == "string" then notifications.error(result.error, "Subagents") end
      list(source.id, result)
    end)
  end

  local function select_model(source, models, model)
    local controls = source.capabilities
    local choices = {}
    for _, item in ipairs(model_options.choices(models)) do
      if not controls.model_ids or vim.tbl_contains(controls.model_ids, item.id) then
        local choice = vim.tbl_extend("force", {}, item)
        choice.selected_reasoning = nil
        if not controls.effort then choice.reasoning, choice.default_reasoning = {}, nil end
        choices[#choices + 1] = choice
      end
    end
    if #choices == 0 then return false end
    model_open = true
    model_picker.open({
      host = host, provider = provider, model_list = choices, hide_context = true,
      selection = { model = model, effort = controls.effort and setting(source, "effort") or nil },
      is_current = current,
      on_dispose = function() model_open = false end,
      on_close = function(_, reason)
        if reason == "user" then
          vim.schedule(function() if current() and not picker.is_open() then list(source.id) end end)
        end
      end,
      on_confirm = function(config)
        if not model_open then return false end
        if controls.effort then
          save(source, "selection", { model = config.model, effort = config.effort })
        else
          save(source, "model", config.model)
        end
        return false
      end,
    })
    return true
  end

  local function edit(source, models, catalog_error, preferences)
    local controls = source.capabilities or {}
    local model = setting(source, "model")
    if model == nil or model == "inherit" then
      model = preference(session, "resolved_model") or preference(session, "model") or "default"
    end
    if controls.model and not preferences and select_model(source, models, model) then return end
    local levels = model_options.reasoning_choices(model_options.find(models, model))
    local rows = {}
    local function add(key, label, choices)
      local value, saved = setting(source, key)
      if key ~= "model" and #choices == 0 and not saved then return end
      local applied = preference(source.applied, key)
      rows[#rows + 1] = {
        id = key, label = label, value = { key = key, choices = choices, label = label },
        columns = { label, display(default_value(source, key)), saved and display(value) or "Inherit",
          applied ~= nil and display(applied) or "—" },
      }
    end
    if controls.enablement then add("enabled", "Availability", { true, false }) end
    if controls.model then add("model", "Model", {}) end
    if controls.effort then add("effort", "Thinking", levels) end
    local subtitle = source.pending and "Saved changes pending provider confirmation." or "Select a preference to change or reset."
    local editable = #rows > 0
    if not editable then
      subtitle = "Read only. This session offers no editable settings for " .. source.name .. "."
      if not has_path(source) then subtitle = subtitle .. " No source file was reported." end
    end
    if catalog_error then
      subtitle = "Model discovery failed. " .. catalog_error
      if editable then subtitle = subtitle .. " You can still reset saved choices." end
    elseif controls.effort and #levels == 0 then
      subtitle = subtitle .. " No thinking levels reported for " .. model .. "."
    end
    rows[#rows + 1] = { id = "back", label = "Back to agents", value = { key = "back" } }
    show({
      id = "definition:" .. source.id, title = source.name,
      subtitle = subtitle,
      column_headers = editable and { "Preference", "Provider default", "Saved choice", "Applied" } or nil,
      option_list = rows,
    }, function(field)
      if field.key == "back" then list(source.id) return end
      if field.key == "model" and select_model(source, models, model) then return end
      local choices = { { id = "inherit", label = "Inherit provider default", value = {} } }
      for _, value in ipairs(field.choices) do
        choices[#choices + 1] = { id = "choice:" .. tostring(value), label = display(value), value = { choice = value } }
      end
      choices[#choices + 1] = { id = "back", label = "Back", value = { back = true } }
      local hint
      if #field.choices == 0 then
        hint = "The catalog has no available choices. You can reset the saved value."
      elseif field.key == "effort" then
        hint = "Thinking levels for " .. model .. "."
        if provider == "claude" then hint = hint .. " Claude can override this default when starting an agent." end
      end
      show({ id = "choices:" .. field.key, title = source.name .. " · " .. field.label,
        subtitle = hint, option_list = choices },
        function(option)
          if option.back then edit(source, models, catalog_error, true) return end
          save(source, field.key, option.choice)
        end)
    end, has_path(source) and function()
      if current() then open_source(source) end
    end or nil, editable and { {
      id = "reset-field", key = control_keys.reset_field, label = "reset field", show_hint = true,
      desc = "Reset the selected agent preference",
      callback = function(context)
        local field = context.option and context.option.value.key
        if field and preference(source.overrides, field) ~= nil then save(source, field) end
      end,
    } } or nil)
  end

  rpc.agent_profile_get(session_id, { reported = true }, function(snapshot, failure)
    if not current() then return end
    if failure then notifications.error(failure, "Subagents") return end
    if not snapshot then return end
    list = function(selected_id, updated)
      snapshot = updated or snapshot
      local options, selected_index, has_source = {}, nil, false
      local has_models, has_toggle = false, false
      local available = snapshot.capabilities.discovery
      local problem = type(snapshot.error) == "string" and snapshot.error or nil
      for _, source in ipairs(snapshot.sources) do
        local label = source.name
        local enabled = setting(source, "enabled")
        if type(enabled) == "boolean" then label = (enabled and "● " or "○ ") .. label end
        local description = type(source.description) == "string" and source.description or ""
        local controls = source.capabilities or {}
        local editable = controls.model or controls.effort or controls.enablement
        has_models = has_models or controls.model
        has_toggle = has_toggle or controls.enablement
        local status = not editable and "Read only" or source.pending and "Pending" or "Edit"
        has_source = has_source or has_path(source)
        local effort = setting(source, "effort")
        local selection = display(setting(source, "model"))
        if effort then selection = selection .. " · " .. effort end
        options[#options + 1] = {
          id = source.id, label = label, value = source,
          columns = { label, selection, status, description },
        }
        if selected_id and source.id == selected_id or selected_name and source.name == selected_name then
          if selected_index then notifications.error("Multiple agents named " .. source.name, "Subagents") return end
          selected_index = #options
        end
      end
      if available and selected_name and not selected_index and not problem then
        notifications.error("The provider did not report subagent " .. selected_name, "Subagents")
        return
      end
      selected_name = nil
      local function visit(context)
        if current() and context.option then open_source(context.option.value) end
      end
      local function open(source, preferences)
        if not current() or busy or not source then return end
        local controls = source.capabilities or {}
        if not controls.model and not controls.effort then
          edit(source, {})
          return
        end
        busy = true
        require("forge.views.harness.provider_catalog").models(false, function(models, error_message)
          busy = false
          if current() and picker.is_open(owner) then edit(source, models or {}, error_message, preferences) end
        end, state)
      end
      local actions = {}
      if has_toggle then
        actions[#actions + 1] = {
          id = "toggle-agent", command = "toggle_field", label = "toggle", show_hint = true,
          desc = "Toggle agent availability",
          callback = function(context)
            local source = context.option and context.option.value
            if source and source.capabilities and source.capabilities.enablement then
              local enabled = setting(source, "enabled")
              save(source, "enabled", enabled == false)
            end
          end,
        }
      end
      if has_models then
        actions[#actions + 1] = {
          id = "preferences", command = "next_field", label = "preferences", show_hint = true,
          desc = "Inspect defaults, saved choices and applied values",
          callback = function(context) open(context.option and context.option.value, true) end,
        }
        actions[#actions + 1] = {
          id = "reset-model", key = control_keys.reset_field, label = "reset model", show_hint = true,
          desc = "Reset the model and thinking level to provider defaults",
          callback = function(context)
            local source = context.option and context.option.value
            local controls = source and source.capabilities
            if controls and controls.model and (preference(source.overrides, "model")
                or controls.effort and preference(source.overrides, "effort")) then
              save(source, controls.effort and "selection" or "model")
            end
          end,
        }
      end
      show({
        id = owner, title = "Subagents · " .. model_options.provider_label(provider),
        subtitle = #options > 0 and problem or nil,
        column_headers = { "Agent", "Model", "Preferences", "Description" }, flexible_column = 4, wrap_column = 4,
        option_list = options, selected_index = selected_index or 1,
        empty_text = problem or (available and "The provider reported no agents." or "Agent discovery is unavailable."),
      }, function(source) open(source, false) end, has_source and visit or nil, actions)
    end
    list()
  end)
end

return Profiles
