local rpc = require("forge.rpc")
local picker_origin = require("forge.views.picker.origin")
local attachment = require("forge.shared.prompt.attachment")
local commands = require("forge.shared.view_command_set")
local keymap_setup = require("forge.shared.keymap_setup")
local notifications = require("forge.infra.notifications")
local model_options = require("forge.shared.prompt.model_options")

local M = {}

---@alias ForgePromptTarget ForgeSessionPromptTarget|ForgeProfilePromptTarget|ForgeTurnPromptTarget|ForgeDiscussionPromptTarget

---@class ForgePromptDestination
---@field window? integer
---@field is_current? fun(): boolean
---@field on_settings_changed? fun()
---@field resize? fun()
---@field parent? integer
---@field composer? boolean

---@class ForgeSessionPromptTarget: ForgePromptDestination
---@field kind "main"|"ask"
---@field session ForgeHarnessPresentationState

---@class ForgeProfilePromptTarget: ForgePromptDestination
---@field kind "profile"
---@field workspace string
---@field provider? string
---@field selection? ForgePromptModelSelection
---@field selection_changed? boolean

---@class ForgeTurnPromptTarget: ForgePromptDestination
---@field kind "turn"
---@field session_id string
---@field turn_id? string
---@field workspace string
---@field question_id? string
---@field revision? integer
---@field session? ForgeHarnessPresentationState
---@field provider? string
---@field selection? ForgePromptModelSelection
---@field selection_changed? boolean

---@class ForgeDiscussionPromptTarget: ForgePromptDestination
---@field kind "discussion"
---@field standalone? boolean
---@field selected_provider? string
---@field resolved_model? string
---@field workspace? string
---@field provider? string
---@field selection? ForgePromptModelSelection
---@field selection_changed? boolean

---@class ForgePromptModelSelection
---@field model? string
---@field effort? string
---@field service_tier? string
---@field context_window? string|userdata

---@class ForgePrompt
---@field buffer integer
---@field target ForgePromptTarget
---@field commands ForgeViewCommandSet
---@field controls? ForgePromptControls
---@field session_id? string
---@field provider? string
---@field pending integer
---@field ask_configuring? boolean
---@field failed? boolean
---@field after_configured? fun()
---@field selection? ForgePromptModelSelection
---@field model_catalog? table
---@field model_waiters? (fun(list?: table[], failure?: string))[]
---@field skill_catalog? table[]

---@type table<integer, ForgePrompt>
local owner_by_buffer = {}

---@class ForgePromptSkillPickerOptions
---@field host { window_list: integer[], control_win: integer }
---@field load fun(completed: fun(skills?: table[], failure?: string))
---@field is_current fun(): boolean
---@field on_insert fun(text: string)

---@class ForgePromptControls
---@field ask_selection fun(state: ForgeHarnessPresentationState): ForgePromptModelSelection
---@field session_selection fun(state: ForgeHarnessPresentationState): ForgePromptModelSelection Read the current session model.
---@field configure_session fun(editor: ForgePrompt, selection: ForgePromptModelSelection, settled: fun(failed: boolean)) Apply a session model change.
---@field change_effort fun(editor: ForgePrompt, direction: integer) Step through available reasoning values.
---@field select_effort fun(editor: ForgePrompt) Open the reasoning effort picker.
---@field select_provider fun(host: { window_list: integer[], control_win: integer }, current: string, choose: fun(provider: string)) Open provider choices for a discussion.
---@field open_config fun(editor: ForgePrompt, changed: fun()) Open configuration for a discussion.
---@field models fun(editor: ForgePrompt, callback: fun(models?: table[], failure?: string)) Read live model choices.
---@field skills fun(editor: ForgePrompt, callback: fun(skills?: table[], failure?: string)) Read live skill choices.
---@field open_skills fun(options: ForgePromptSkillPickerOptions) Open skills at the supplied window.
---@field open_models fun(options: ForgeHarnessModelPickerOptions) Open models for the supplied provider.
---@field step_discussion_effort fun(editor: ForgePrompt, direction: integer, models: table[], completed: fun(selection?: ForgePromptModelSelection, failure?: string)) Select the next discussion model or effort.
---@field configure_ask fun(state: ForgeHarnessPresentationState, selection: ForgePromptModelSelection, completed: fun(failure?: string)) Save Ask settings.
---@field configure_turn fun(state: ForgeHarnessPresentationState, selection: ForgePromptModelSelection, completed: fun(failure?: string)) Queue turn settings.
---@field bind_session_actions fun(editor: ForgePrompt) Add feature actions under shared command IDs.

---@type (fun(): ForgePromptControls)?
local load_controls

---Bind the feature controls used by shared prompt destinations.
---@param factory fun(): ForgePromptControls
function M.setup_controls(factory)
  load_controls = factory
end

---Whether adding a preamble would displace the draft's skill invocation.
---@param text string
---@return boolean
function M.has_leading_skill(text)
  local token = text:match("^%s*(%S+)")
  return token ~= nil and token:match("^%$[%w_.:%-]+$") ~= nil
end

---@param buffer integer
function M.prepare_buffer(buffer)
  if vim.b[buffer].forge_atomic_completion then return end
  require("forge.text").detach(buffer)
  require("forge.shared.accepted_completion").attach(buffer)
end

---@param buffer integer
---@return ForgePrompt?
function M.get(buffer)
  return owner_by_buffer[buffer]
end

---@param editor ForgePrompt
function M.workspace(editor)
  local target = editor.target
  return target.workspace or (target.session and target.session.session and target.session.session.workspace)
    or vim.b[editor.buffer].forge_workspace
    or vim.api.nvim_buf_call(editor.buffer, vim.fn.getcwd)
end

---@param editor ForgePrompt
function M.current(editor)
  local target = editor.target
  local state = target.session
  local active = state and state.session
  return owner_by_buffer[editor.buffer] == editor and vim.api.nvim_buf_is_valid(editor.buffer)
    and (not target.is_current or target.is_current())
    and (target.composer or (editor.session_id == (active and active.id)
      and editor.provider == (active and active.provider)))
end

---@param editor ForgePrompt
---@return fun(): boolean
function M.capture_owner(editor)
  local state = editor.target.session
  local active = state and state.session
  local session_id, provider = active and active.id, active and active.provider
  local runtime_epoch = state and state.runtime_epoch
  local selected_provider = editor.target.selected_provider
  return function()
    local current = state and state.session
    return M.current(editor) and session_id == (current and current.id) and provider == (current and current.provider)
      and runtime_epoch == (state and state.runtime_epoch) and editor.target.selected_provider == selected_provider
  end
end

---@param editor ForgePrompt
---@return ForgePromptModelSelection
function M.selection(editor)
  local target = editor.target
  if editor.selection then return editor.selection end
  if target.kind == "discussion" then
    if target.selection then return target.selection end
    local configured = require("forge.infra.config").options.harness
    return { model = configured.model, effort = configured.effort, service_tier = "default" }
  end
  if target.kind == "profile" then
    return vim.tbl_extend("force", { service_tier = "default" },
      target.selection or {})
  end
  local state = target.session
  if not (state and state.session) then return {} end
  if target.kind == "ask" then
    local selected = editor.controls and editor.controls.ask_selection(state) or {}
    return { model = selected.model, effort = selected.effort, service_tier = selected.service_tier }
  end
  return editor.controls and editor.controls.session_selection(state) or {}
end

---@param editor ForgePrompt
---@return table
function M.capability(editor)
  local target = editor.target
  if editor.model_catalog then return editor.model_catalog.capability or {} end
  if target.provider then
    local provider = require("forge.client").provider_map()[target.provider]
    if provider then return provider.capability or {} end
  end
  local state = editor.target.session
  return (state and state.capability) or {}
end

---@param editor ForgePrompt
---@param callback fun(skills?: table[], failure?: string)
function M.skills(editor, callback)
  local target = editor.target
  local state = target.session
  if editor.controls and state and state.session and (not target.provider or target.provider == state.session.provider) then
    local capability = state.capability or {}
    if not (capability.catalog and capability.catalog.skill) then callback(nil) return end
    editor.controls.skills(editor, callback)
    return
  end
  if editor.skill_catalog then callback(editor.skill_catalog) return end
  local current = M.capture_owner(editor)
  rpc.settings_get(nil, {
    workspace = M.workspace(editor), provider = target.provider, include_skills = true,
  }, function(result, failure)
    if not current() then callback({}) return end
    if failure then callback(nil, failure) return end
    editor.skill_catalog = result and type(result.skill_catalog) == "table" and result.skill_catalog or nil
    callback(editor.skill_catalog)
  end)
end

local function open_profile_skills(editor)
  local window = editor.target.window or vim.fn.bufwinid(editor.buffer)
  if not vim.api.nvim_win_is_valid(window) then return end
  M.open_picker(editor, function()
    editor.controls.open_skills({
      host = { window_list = { editor.target.parent or window }, control_win = window },
      load = function(completed) M.skills(editor, completed) end,
      is_current = M.capture_owner(editor),
      on_insert = function(text)
        vim.api.nvim_buf_set_text(editor.buffer, 0, 0, 0, 0, { text })
      end,
    })
  end)
end

---@param editor ForgePrompt
---@param callback fun(list?: table[], failure?: string)
function M.models(editor, callback)
  local target = editor.target
  if target.session and editor.controls then
    editor.controls.models(editor, callback)
    return
  end
  if editor.model_catalog then callback(editor.model_catalog.models) return end
  if editor.model_waiters then
    editor.model_waiters[#editor.model_waiters + 1] = callback
    return
  end
  local waiting = { callback }
  editor.model_waiters = waiting
  local current = M.capture_owner(editor)
  local function complete(models, failure)
    if editor.model_waiters == waiting then editor.model_waiters = nil end
    for _, deliver in ipairs(waiting) do deliver(models, failure) end
  end
  local function receive(result, failure)
    if not current() or editor.model_waiters ~= waiting then complete({}) return end
    if failure then complete(nil, failure) return end
    local catalog = result and (result.model_catalog or result)
    if type(catalog) ~= "table" or type(catalog.models) ~= "table" then
      complete(nil, "The provider model catalog is unavailable")
      return
    end
    if target.kind == "discussion" then
      target.provider = target.provider or result.selected_provider
      -- The catalog previews a fresh session. A saved thread or a user choice owns its own settings.
      if not target.selection and not target.selection_changed then
        local initial = catalog.initial_model or result.provider or {}
        target.selection = vim.tbl_extend("force", M.selection(editor), {
          model = initial.model, effort = initial.effort, service_tier = initial.service_tier,
          context_window = initial.context_window,
        })
      end
    elseif target.kind == "profile" and result.selected_provider then
      target.provider = target.provider or result.selected_provider
      local defaults = type(result.provider) == "table" and result.provider or {}
      target.selection = vim.tbl_extend("force", {
        model = defaults.model, effort = defaults.effort, service_tier = defaults.service_tier,
        context_window = defaults.context_window,
      }, target.selection or {})
    end
    if target.kind == "profile" or target.kind == "discussion" then
      local selected = target.selection
      local model = selected and model_options.find(catalog.models, selected.model or "default")
      if model and selected then
        selected.model = model.id
        selected.effort = model_options.thinking(model, selected.effort or model.selected_reasoning)
      end
    end
    editor.model_catalog = catalog
    complete(catalog.models)
  end
  rpc.settings_get(nil, { workspace = M.workspace(editor),
    provider = target.provider, include_models = true }, receive)
end

local function settled(editor, failed)
  editor.pending = editor.pending - 1
  editor.failed = editor.failed or failed
  if editor.pending ~= 0 then return end
  editor.selection = nil
  if editor.target.on_settings_changed and M.current(editor) then editor.target.on_settings_changed() end
  local action = editor.after_configured
  editor.after_configured = nil
  if action and not editor.failed and M.current(editor) then action() end
end

local function begin_configuration(editor)
  if editor.pending == 0 then editor.failed = nil end
  editor.pending = editor.pending + 1
end

---@param editor ForgePrompt
---@param action fun()
function M.when_configured(editor, action)
  if editor.pending > 0 then editor.after_configured = action else action() end
end

---@param editor ForgePrompt
---@param selection ForgePromptModelSelection
function M.configure(editor, selection)
  if not M.current(editor) then return end
  local target = editor.target
  local previous = M.selection(editor)
  local selected = vim.tbl_extend("force", previous, selection)
  if selection.model and selection.model ~= previous.model then selected.effort = selection.effort end
  if target.kind == "profile" or target.kind == "discussion" then
    target.selection = selected
    target.selection_changed = true
    if target.on_settings_changed then target.on_settings_changed() end
    return
  end
  local state = target.session
  if not (editor.controls and state and state.session) then return end
  editor.selection = selected
  if target.on_settings_changed then target.on_settings_changed() end
  if target.kind == "ask" then
    if editor.ask_configuring then return end
    begin_configuration(editor)
    editor.ask_configuring = true
    local current = M.capture_owner(editor)
    local function write(selected)
      editor.controls.configure_ask(state, {
        model = selected.model, effort = selected.effort, service_tier = selected.service_tier,
      }, function(failure)
        if current() and editor.selection and editor.selection ~= selected then
          write(editor.selection)
          return
        end
        editor.ask_configuring = nil
        if failure and current() then notifications.error(failure, "Ask model") end
        settled(editor, failure ~= nil or not current())
      end)
    end
    write(editor.selection)
    return
  end
  begin_configuration(editor)
  if target.kind == "turn" then
    editor.controls.configure_turn(state, selection,
      function(failure)
        if failure and M.current(editor) then notifications.error(failure, "Prompt model") end
        settled(editor, failure ~= nil)
      end)
  else
    editor.controls.configure_session(editor, selection, function(failed) settled(editor, failed) end)
  end
end

---@param editor ForgePrompt
---@param present fun()
function M.open_picker(editor, present)
  if not M.current(editor) then return end
  picker_origin.present_from_prompt(editor.buffer, present)
end

local function with_models(editor, action)
  local current = M.capture_owner(editor)
  begin_configuration(editor)
  M.models(editor, function(models, failure)
    if current() then
      if failure then notifications.error(failure, "Prompt model")
      else action(models or {}) end
    end
    settled(editor, failure ~= nil or not current())
  end)
end

local function select_model(editor)
  local target = editor.target
  if target.kind ~= "profile" and target.kind ~= "discussion"
    and M.capability(editor).model_selection ~= true then return end
  local current = M.capture_owner(editor)
  M.models(editor, function(models, failure)
    if not current() or vim.api.nvim_get_current_buf() ~= editor.buffer then return end
    if failure then notifications.error(failure, "Prompt model") return end
    if target.kind == "discussion" and M.capability(editor).model_selection ~= true then return end
    local window = target.window or vim.fn.bufwinid(editor.buffer)
    if not vim.api.nvim_win_is_valid(window) then return end
    local state = target.session
    local selected = M.selection(editor)
    M.open_picker(editor, function()
      editor.controls.open_models({
        host = { window_list = { target.parent or window }, control_win = window },
        model_list = models,
        provider = target.provider or (state and state.session and state.session.provider),
        capability = M.capability(editor), current_model = selected.model, current_speed = selected.service_tier,
        is_current = current, hide_context = target.kind ~= "main" and target.kind ~= "discussion",
        selection = selected,
        on_confirm = function(selection)
          if current() then M.configure(editor, selection) end
        end,
      })
    end)
  end)
end

local function change_effort(editor, direction)
  local target = editor.target
  if target.kind == "main" and target.composer then
    editor.controls.change_effort(editor, direction)
    return
  end
  with_models(editor, function(models)
    if target.kind == "discussion" and target.provider then
      local current = M.capture_owner(editor)
      begin_configuration(editor)
      editor.controls.step_discussion_effort(editor, direction, models, function(selection, failure)
        if current() and failure then
          notifications.error(failure, "Harness effort")
        elseif current() and selection then
          M.configure(editor, selection)
        end
        settled(editor, failure ~= nil or not current())
      end)
      return
    end
    local selected = M.selection(editor)
    local model = model_options.find(models, selected.model)
    local effort = model_options.step_thinking(model, selected.effort, direction)
    if effort and effort ~= model_options.thinking(model, selected.effort) then M.configure(editor, { effort = effort }) end
  end)
end

local function toggle_speed(editor, speed)
  with_models(editor, function(models)
    local selected = M.selection(editor)
    if vim.tbl_contains(model_options.speeds(model_options.find(models, selected.model), M.capability(editor)), speed) then
      M.configure(editor, { service_tier = selected.service_tier == speed and "default" or speed })
    else
      notifications.warn("The selected model does not support " .. speed .. " mode", "Forge prompt")
    end
  end)
end

---Delete an accepted path as a unit, otherwise honor the register and count for native x.
function M.delete_path_or_character()
  if require("forge.shared.accepted_completion").delete_at_cursor() then return end
  vim.cmd.normal({ args = { '"' .. vim.v.register .. vim.v.count1 .. "x" }, bang = true })
end

---Refresh a draft after a change to its provider or the provider's defaults.
local function refresh_defaults(editor)
  local target = editor.target
  if not target.selection_changed then target.selection = nil end
  editor.model_catalog, editor.skill_catalog, editor.model_waiters = nil, nil, nil
  if target.on_settings_changed then target.on_settings_changed() end
  with_models(editor, function() end)
end

local function select_provider(editor)
  local target = editor.target
  local window = target.window or vim.fn.bufwinid(editor.buffer)
  local current = M.capture_owner(editor)
  M.open_picker(editor, function()
    editor.controls.select_provider({ window_list = { target.parent or window }, control_win = window },
      target.provider or require("forge.infra.config").options.harness.provider, function(provider)
        if not current() or provider == target.provider then return end
        target.selected_provider, target.provider = provider, provider
        target.selection_changed = nil
        refresh_defaults(editor)
      end)
  end)
end

local function register_controls(editor)
  local set, target = editor.commands, editor.target
  commands.register(set, "delete_completed_path", M.delete_path_or_character)
  if not editor.controls then return end
  if not commands.action(set, "model") then
    commands.register(set, "model", function() select_model(editor) end)
  end
  commands.register(set, "effort", function() editor.controls.select_effort(editor) end)
  commands.register(set, "effort_down", function() change_effort(editor, -1) end)
  commands.register(set, "effort_up", function() change_effort(editor, 1) end)
  if target.kind == "discussion" and target.standalone then
    commands.register(set, "provider", function() select_provider(editor) end)
    commands.register(set, "config", function()
      local current = M.capture_owner(editor)
      M.open_picker(editor, function()
        editor.controls.open_config(editor, function()
          if current() then refresh_defaults(editor) end
        end)
      end)
    end)
  end
  if target.kind == "profile" or target.kind == "discussion" then
    commands.register(set, "skills", function() open_profile_skills(editor) end)
  end
  if not (target.session and target.session.session) or target.composer then return end
  editor.controls.bind_session_actions(editor)
end

---@param buffer integer
---@param target ForgePromptTarget
---@param command_set? ForgeViewCommandSet
---@return ForgePrompt
function M.attach(buffer, target, command_set)
  local active = target.session and target.session.session
  local editor = {
    buffer = buffer, target = target, commands = command_set or commands.new(),
    session_id = active and active.id, provider = active and active.provider, pending = 0,
    controls = load_controls and load_controls(),
  }
  owner_by_buffer[buffer] = editor
  M.prepare_buffer(buffer)
  attachment.attach(buffer, target.resize or function() end)
  require("forge.text").attach(buffer, { kind = "prompt", root = M.workspace(editor) })
  register_controls(editor)
  keymap_setup.setup_view_keymaps(buffer, "harness", editor.commands)
  vim.api.nvim_create_autocmd("BufWipeout", { buffer = buffer, once = true, callback = function()
    if owner_by_buffer[buffer] == editor then owner_by_buffer[buffer] = nil end
  end })
  return editor
end

---Capture the visible draft before the next key, unless configuration is still pending.
---@param editor ForgePrompt
---@param publish fun(draft: ForgePromptDraft)
function M.submit_current(editor, publish)
  local current = M.capture_owner(editor)
  if not current() then return end
  local tick = vim.api.nvim_buf_get_changedtick(editor.buffer)
  M.when_configured(editor, function()
    if not current() or tick ~= vim.api.nvim_buf_get_changedtick(editor.buffer) then return end
    if attachment.pending(editor.buffer) then
      notifications.warn("Wait for the attachment selection to finish", "Forge prompt")
      return
    end
    require("forge.text").invalidate(editor.buffer)
    publish(attachment.capture(editor.buffer))
  end)
end

---@param editor ForgePrompt
---@param publish fun(draft: ForgePromptDraft)
function M.submit(editor, publish)
  local current = M.capture_owner(editor)
  require("forge.shared.prompt.paste").after_pending_paste(function() return editor.buffer end, function()
    if current() then M.submit_current(editor, publish) end
  end)()
end

---@param editor ForgePrompt
---@param label string
function M.supports_command(editor, label)
  if editor.target.composer then return true end
  label = label:match("^(/model)%s") or label:match("^(/effort)%s") or label
  for _, spec in ipairs(require("forge.shared.keymaps").prompt_specs) do
    if spec.prompt_slash == label and commands.action(editor.commands, spec.id) then return true end
  end
  return label == "/fast" or label == "/ultrafast"
end

---@param editor ForgePrompt
---@param parsed? ForgeHarnessSlashCommand
---@return boolean
function M.dispatch_command(editor, parsed)
  if not M.current(editor) or editor.target.composer then return false end
  local composer = parsed ~= nil
  parsed = parsed or require("forge.shared.prompt.slash_command").parse(vim.api.nvim_get_current_line())
  if parsed.kind ~= "command" then return false end
  local line = parsed.label
  local prefix, argument = parsed.name, parsed.argument or ""
  local row = vim.api.nvim_win_get_cursor(0)[1]
  local function clear()
    if not composer then
      vim.api.nvim_buf_set_lines(editor.buffer, row - 1, row, true, { "" })
      return
    end
    if vim.api.nvim_get_current_buf() == editor.buffer then vim.cmd.stopinsert() end
    local attachments = attachment.capture(editor.buffer).attachments
    vim.api.nvim_buf_set_lines(editor.buffer, 0, -1, true, { "" })
    attachment.restore(editor.buffer, attachments)
  end
  if (prefix == "/model" or prefix == "/effort") and argument ~= "" and M.supports_command(editor, prefix) then
    local tick = vim.api.nvim_buf_get_changedtick(editor.buffer)
    with_models(editor, function(models)
      if tick ~= vim.api.nvim_buf_get_changedtick(editor.buffer) then return end
      local selected = M.selection(editor)
      local selection, failure
      if prefix == "/model" then
        local configured, _, reason = model_options.resolve_command(models, argument, false)
        selection, failure = configured, reason
        if selection and selection.model ~= selected.model then
          local model = model_options.find(models, selection.model)
          selection.effort = model_options.thinking(model, selection.effort or model and model.selected_reasoning)
          selection.service_tier = "default"
          if editor.target.kind == "discussion" then selection.context_window = vim.NIL end
        end
      else
        local model = model_options.find(models, selected.model)
        local reasoning = model_options.reasoning_choices(model)
        if vim.tbl_contains(reasoning, argument) or argument == "default" and #reasoning > 0 then
          selection = { effort = model_options.thinking(model, argument) }
        else
          failure = "Choose a thinking level offered by the selected model"
        end
      end
      if not selection then
        notifications.warn(failure or "Choose an available model and thinking level", "Forge prompt")
        return
      end
      clear()
      M.configure(editor, selection)
    end)
    return true
  end
  if line == "/fast" or line == "/ultrafast" then
    clear()
    toggle_speed(editor, line:sub(2))
    return true
  end
  for _, spec in ipairs(require("forge.shared.keymaps").prompt_specs) do
    if spec.prompt_slash == line and commands.action(editor.commands, spec.id) then
      clear()
      return commands.dispatch(editor.commands, spec.id, {})
    end
  end
  return false
end

return M
