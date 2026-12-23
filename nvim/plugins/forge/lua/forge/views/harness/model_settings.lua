local activity = require("forge.views.harness.activity")
local client = require("forge.client")
local config = require("forge.infra.config")
local model_picker = require("forge.views.harness.model_picker")
local model_selection = require("forge.views.harness.model_selection")
local notifications = require("forge.infra.notifications")
local picker = require("forge.views.picker")
local picker_host = require("forge.views.harness.picker_host")
local prompt_submission = require("forge.views.harness.prompt_submission")
local rpc = require("forge.rpc")
local session = require("forge.session")
local winbar = require("forge.views.harness.winbar")

local M = {}

---@class ForgeEffortPreview
---@field change {model?: string, effort?: string, service_tier?: string, context_window?: string|vim.NIL}
---@field base ForgeModelJump
---@field session_id string
---@field provider string
---@field generation integer
---@field runtime_epoch? string

---Step through the target session's thinking levels or provider jumplist without changing focus.
---@param direction integer
---@param state? ForgeHarnessPresentationState Defaults to the current Harness presentation.
function M.change_effort(direction, state)
  state = state or session.harness
  if not state.session or not state.session.provider or state.switching_provider then return end
  if state.host_error then notifications.error(state.host_error, "Harness effort") return end
  local session_id, provider = state.session.id, state.session.provider
  local generation, runtime_epoch = client.host_get_generation(), state.runtime_epoch
  local options = require("forge.shared.prompt.model_options")
  local jumplist = require("forge.views.harness.model_jumplist")
  local function current_session()
    return state.session and state.session.id == session_id and state.session.provider == provider
      and client.host_get_generation() == generation and state.runtime_epoch == runtime_epoch
      and not state.switching_provider and not state.host_error
  end
  local function step(model_list, entries)
    if not current_session() then return end
    local destination, source = jumplist.step(model_list, entries, model_selection.selected_settings(state), direction,
      state.capability or {})
    if not destination or not source then return end
    local previous = state.effort_preview
    if previous and (previous.session_id ~= session_id or previous.provider ~= provider
        or previous.generation ~= generation or previous.runtime_epoch ~= runtime_epoch) then previous = nil end
    local base = previous and previous.base or source
    local base_tier = base.service_tier
    local effort, tier = destination.effort, destination.service_tier
    local change = jumplist.change(base, destination)
    ---@type ForgeEffortPreview
    local preview = { change = change, base = base,
      session_id = session_id, provider = provider, generation = generation, runtime_epoch = runtime_epoch }
    state.effort_preview = (change.model or effort ~= base.effort or tier ~= base_tier or change.context_window) and preview or nil
    winbar.refresh(state)
    if not state.effort_preview then return end
    vim.defer_fn(function()
      if state.effort_preview ~= preview then return end
      state.effort_preview = nil
      if not current_session() then return end
      local setting = model_selection.selected_settings(state)
      local source = options.find(model_list, setting.model)
      if not source or source.id ~= base.model or options.thinking(source, setting.effort) ~= base.effort
        or setting.service_tier ~= base_tier or options.context_id(source, setting.context_window) ~= base.context_window then
        winbar.refresh(state)
        return
      end
      M.configure(change, nil, state)
    end, 400)
  end
  require("forge.views.harness.provider_catalog").models(false, function(model_list, failure)
    if not current_session() then return end
    if failure then notifications.error(failure, "Harness effort") return end
    jumplist.load(provider, function(entries, error)
      if not current_session() then return end
      if error then notifications.error(error, "Harness effort") return end
      step(model_list, entries)
    end)
  end, state)
end

function M.select_effort(editor)
  local state = not editor and session.harness or editor.target.session
  if not editor and state.capability.effort_selection ~= true then
    state.configuration_error = "The current provider does not support reasoning effort selection"
    winbar.refresh()
    return
  end
  local detail_list = {
    minimal = "Fastest reasoning for straightforward work.",
    low = "Light reasoning for routine changes.",
    medium = "Balanced reasoning for everyday work.",
    high = "Deeper reasoning for complex changes.",
    xhigh = "Maximum reasoning for the hardest work.",
  }
  local shared_prompt = editor and require("forge.shared.prompt")
  local session_id = state and state.session and state.session.id
  local loading_owner = "harness-effort-loading-" .. tostring(session_id)
  local loading = not editor and (state.model_provider ~= (state.session and state.session.provider)
    or type(state.model_list) ~= "table")
  if loading then
    picker.open({ owner = loading_owner, host = picker_host.for_session(state), page_list = { {
      id = "effort-loading", title = "Select Reasoning Effort", option_list = {}, empty_text = "Loading reasoning options...",
    } }, on_confirm = function() return false end })
  end
  local current = editor and shared_prompt.capture_owner(editor)
    or function() return session.harness == state and state.session and state.session.id == session_id end
  local function show(model_list, failure)
    if not current() then return end
    if failure then
      if loading and picker.is_open(loading_owner) then picker.close() end
      notifications.error(failure, "Harness effort")
      return
    end
    if loading and not picker.is_open(loading_owner) then return end
    local selection = editor and shared_prompt.selection(editor) or M.prompt_selection(state)
    local model_options = require("forge.shared.prompt.model_options")
    local model = model_options.find(model_list, selection.model)
    local choice = model_options.reasoning_choices(model)
    local current_effort = model_options.thinking(model, selection.effort)
    local options = vim.tbl_map(function(effort)
      return { label = effort, detail = detail_list[effort] or "Provider-advertised reasoning choice", value = effort }
    end, choice)
    local function open(host)
      picker_host.choose(state, "Select Reasoning Effort", nil, options, function(effort)
        if not current() then return end
        if editor then shared_prompt.configure(editor, { effort = effort }) else M.configure({ effort = effort }) end
      end, { host = host, selected_index = current_effort and math.max(1, vim.fn.index(choice, current_effort) + 1) or 1,
        empty_text = "The selected model advertises no reasoning choices." })
    end
    if not editor then open() return end
    local window = editor.target.window or vim.fn.bufwinid(editor.buffer)
    if not vim.api.nvim_win_is_valid(window) or vim.api.nvim_get_current_buf() ~= editor.buffer then return end
    shared_prompt.open_picker(editor, function()
      open({ window_list = { editor.target.parent or window }, control_win = window })
    end)
  end
  if editor then shared_prompt.models(editor, show)
  else require("forge.views.harness.provider_catalog").models(false, show, state) end
end

---@param tier "default"|"fast"|"ultrafast"
function M.configure_service_tier(tier)
  local state = session.harness
  if (tier == "fast" and state.capability.fast_mode ~= true)
    or (tier == "ultrafast" and state.capability.ultrafast_mode ~= true)
  then
    state.configuration_error = "The current provider does not support " .. tier .. " mode"
    winbar.refresh()
    return
  end
  if tier == "default" then M.configure({ service_tier = tier }) return end
  local session_id = state.session and state.session.id
  local selected_model = model_selection.selected_settings(state).model
  local function apply(models, failure)
    if not state.session or state.session.id ~= session_id or model_selection.selected_settings(state).model ~= selected_model then return end
    local options = require("forge.shared.prompt.model_options")
    local model = options.find(models, selected_model)
    if failure or not vim.tbl_contains(options.speeds(model, state.capability), tier) then
      state.configuration_error = failure or ("Model " .. tostring(selected_model) .. " does not support " .. tier .. " mode")
      notifications.error(state.configuration_error, "Harness speed")
      winbar.refresh()
      return
    end
    M.configure({ service_tier = tier })
  end
  if state.model_provider == state.session.provider and state.model_list then apply(state.model_list)
  else require("forge.views.harness.provider_catalog").models(false, apply) end
end

---@param tier "fast"|"ultrafast"
function M.toggle_service_tier(tier)
  local state = session.harness
  M.configure_service_tier(model_selection.selected_settings(state).service_tier == tier and "default" or tier)
end

function M.select_model(on_confirm)
  local state = session.harness
  on_confirm = type(on_confirm) == "function" and on_confirm or function(value)
    M.configure(value)
  end
  local provider = state.session and state.session.provider or config.options.harness.provider
  local session_id = state.session and state.session.id
  local loading_owner = "harness-model-loading-" .. tostring(session_id)
  local loading = state.model_provider ~= provider or type(state.model_list) ~= "table"
  local function is_current()
    return session.harness == state and state.session and state.session.id == session_id
      and state.session.provider == provider
      and (not loading or picker.is_open(loading_owner))
  end
  if state.capability.model_selection ~= true then
    notifications.warn("The current provider does not support model selection", "ForgeHarness")
    return
  end
  if not provider then
    prompt_submission.report_uninitialized(state, "ForgeHarness")
    return
  end
  if loading then
    picker.open({ owner = loading_owner, host = picker_host.for_session(state), page_list = { {
      id = "model-loading", title = "Select Model", option_list = {}, empty_text = "Loading models...",
    } }, on_confirm = function() return false end })
  end
  local function open_model_picker(model_list)
    if not is_current() then return end
    loading = false
    local state = session.harness
    local selected = M.prompt_selection(state)
    model_picker.open({
      host = picker_host.for_session(state),
      model_list = model_list,
      provider = provider,
      capability = state.capability, current_speed = selected.service_tier,
      is_current = is_current,
      current_model = selected.model, selection = selected,
        edit_jumplist = true,
      on_confirm = on_confirm,
    })
  end
  require("forge.views.harness.provider_catalog").models(false, function(model_list, request_error)
    if not is_current() then return end
    if request_error then
      if loading and picker.is_open(loading_owner) then picker.close() end
      notifications.error(request_error, "Harness model")
      return
    end
    open_model_picker(model_list or {})
  end)
end

---Get the session settings for an editor that owns this destination.
---@param state ForgeHarnessPresentationState
function M.prompt_selection(state)
  local selection = model_selection.selected_settings(state)
  local options = require("forge.shared.prompt.model_options")
  local catalog = model_selection.loaded_model_catalog(state)
  local model = options.find(catalog, selection.model)
  if model then
    selection.model, selection.effort = model.id, options.thinking(model, selection.effort)
  end
  return selection
end

-- A different set of fields can select another persistence target. Keep each sandbox override's completion.
local function same_configuration_fields(first, later)
  if first.sandbox_override then return false end
  for key in pairs(first) do if later[key] == nil then return false end end
  for key in pairs(later) do if first[key] == nil then return false end end
  return true
end

---Coalesce consecutive edits to the same settings while a previous request is in flight.
---@param state ForgeHarnessPresentationState
---@param session_id string
---@param generation integer
function M.send_configuration_batch(state, session_id, generation)
  local batch, change = {}, nil
  for _, request in ipairs(state.configuration_requests or {}) do
    if request.session_id == session_id and request.generation == generation then
      if request.sent then return end
      if change and not same_configuration_fields(change, request.change) then break end
      batch[#batch + 1] = request
      change = request.change
    end
  end
  if #batch == 0 then return end
  for _, request in ipairs(batch) do request.sent = true end
  rpc.active.configure(session_id, change, function(_, failure, detail)
    for _, request in ipairs(batch) do
      for index, candidate in ipairs(state.configuration_requests or {}) do
        if candidate == request then table.remove(state.configuration_requests, index) break end
      end
    end
    local current = state.session and state.session.id == session_id and client.host_get_generation() == generation
    if not current then
      if session.harness == state then winbar.refresh() end
      for _, request in ipairs(batch) do
        if request.completed then request.completed(false) end
      end
      return
    end
    -- The winbar rejection describes the latest settings attempt, so an accepted change retires it.
    if not failure then state.configuration_error = nil
    elseif detail and detail.code == "configuration_resume_failed" then
      state.configuration_error = nil
      notifications.error(failure, "ForgeHarness")
    elseif not detail or detail.code ~= "command_interrupted" then M.report_configuration_error(failure) end
    for _, request in ipairs(batch) do
      if request.completed then request.completed(not failure) end
    end
    M.send_configuration_batch(state, session_id, generation)
    winbar.refresh(state)
    winbar.render(state)
  end)
end

---@param next_config table
---@param completed? fun(applied: boolean)
function M.configure(next_config, completed, target_state)
  local state = target_state or session.harness
  if next_config.model or next_config.effort then state.effort_preview = nil end
  local session_id, generation = state.session.id, client.host_get_generation()
  -- The host answers once the change is applied, after any running turn stopped and restarted on
  -- it. Until then the winbar shows the change, with the waiting marker when a turn holds it back.
  -- The host applies changes in order, so a change sent behind a waiting one waits too. An idle
  -- change shows no marker even while the host's owner reads `working` to validate it.
  local waiting = activity.turn_pending(state)
  for _, earlier in ipairs(state.configuration_requests or {}) do
    if earlier.waiting and earlier.session_id == session_id and earlier.generation == generation then waiting = true end
  end
  local request = { change = vim.deepcopy(next_config), waiting = waiting,
    session_id = session_id, generation = generation, runtime_epoch = state.runtime_epoch, completed = completed }
  state.configuration_requests = state.configuration_requests or {}
  table.insert(state.configuration_requests, request)
  winbar.refresh()
  M.send_configuration_batch(state, session_id, generation)
end

---@param message string
function M.report_configuration_error(message)
  notifications.error("Configuration rejected: " .. message, "ForgeHarness")
end

return M
