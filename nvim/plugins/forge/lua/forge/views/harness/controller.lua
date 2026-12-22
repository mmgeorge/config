local control_keys = require("forge.shared.keymaps").controls
local M = {}

local client = require("forge.client")
local rpc = require("forge.rpc")
local command_set = require("forge.shared.view_command_set")
local config = require("forge.infra.config")
local keymap_setup = require("forge.shared.keymap_setup")
local winbar = require("forge.shared.winbar")
local notifications = require("forge.infra.notifications")
local diagnostic = require("forge.views.harness.diagnostic")
local perf = require("forge.infra.perf")
local layout = require("forge.views.harness.layout")
local session = require("forge.session")
local prompt_history = require("forge.views.harness.prompt_history")
local provider_picker = require("forge.views.harness.provider_picker")
local provider_usage = require("forge.views.harness.provider_usage")
local session_fork = require("forge.views.harness.session_fork")
local session_open = require("forge.views.harness.session_open")
local context_status = require("forge.views.harness.context_status")
local model_picker = require("forge.views.harness.model_picker")
local snapshot = require("forge.views.harness.snapshot")
local picker = require("forge.views.picker")
local question_presentation = require("forge.views.harness.question_presentation")
local recap = require("forge.views.harness.recap")
local session_navigation = require("forge.views.harness.session_navigation")
local task_control = require("forge.views.harness.task")
local queue_editor = require("forge.views.harness.queue_editor")
local attachment = require("forge.views.harness.attachment")
local prompt_submission = require("forge.views.harness.prompt_submission")
local tabline = require("forge.views.harness.tabline")
local input_state = require("forge.views.harness.input_state")
local activity = require("forge.views.harness.activity")
local slash_command = require("forge.views.harness.slash_command")

local queue_namespace = vim.api.nvim_create_namespace("ForgeHarnessQueue")
local render_observer_for_test = nil
local begin_request
local configure_now
local render_status_hint

---@param state table
---@param field "model"|"effort"|"service_tier"
---@return string
local function applied_setting(state, field)
  if field == "service_tier" then return (state.session and state.session.service_tier) or "default" end
  return (state.session and state.session[field]) or config.options.harness[field]
end

---List the model, thinking, and speed changes the host has not applied yet, in the order it
---applies them, each marked `waiting` when existing work holds it back. Changes apply in the order
---they were sent. One sent while a turn runs waits for that turn to stop and restart, and so does
---every change sent after it. A queued `/model` entry applies only at its hand-off, after every
---change already sent. An idle change applies within the host's own validation and is listed
---without `waiting`. A change sent for another session or to a host that has since been replaced
---no longer applies here.
---@param state table
---@return { change: table, waiting: boolean }[]
local function pending_configuration_list(state)
  local pending_list = {}
  for _, request in ipairs(state.configuration_requests or {}) do
    if request.session_id == (state.session and state.session.id)
      and request.generation == client.host_get_generation() then
      pending_list[#pending_list + 1] = { change = request.change, waiting = request.waiting == true }
    end
  end
  local preview = state.effort_preview
  if preview and state.session and preview.session_id == state.session.id
    and preview.provider == state.session.provider and preview.runtime_epoch == state.runtime_epoch
    and preview.generation == client.host_get_generation() then
    pending_list[#pending_list + 1] = { change = preview.change, waiting = true }
  end
  for _, group in ipairs({ state.pending_handoff, state.pending_submit, state.queue }) do
    for _, entry in ipairs(group or {}) do
      if type(entry.config) == "table" then pending_list[#pending_list + 1] = { change = entry.config, waiting = true } end
    end
  end
  return pending_list
end

---Get the model, thinking, and speed the session will use once every pending change applies, and
---whether any of them waits for existing work. A model change without a thinking level takes that
---model's default, as the host applies it.
---@param state table
---@return { model: string, effort: string?, service_tier: string, context_window: string?, waiting: boolean }
local function selected_settings(state)
  local selected = {
    model = applied_setting(state, "model"),
    effort = applied_setting(state, "effort"),
    service_tier = applied_setting(state, "service_tier"),
    context_window = state.session and state.session.context_window,
    waiting = false,
  }
  local catalog = state.session and state.model_provider == state.session.provider and state.model_list or nil
  for _, pending in ipairs(pending_configuration_list(state)) do
    local change = pending.change
    if type(change.model) == "string" and change.model ~= selected.model then
      selected.model = change.model
      local options = require("forge.views.harness.model_options")
      local model = options.find(catalog, change.model)
      selected.effort = options.thinking(model, nil)
    end
    if type(change.effort) == "string" then selected.effort = change.effort end
    if type(change.service_tier) == "string" then selected.service_tier = change.service_tier end
    if change.context_window ~= nil then
      selected.context_window = type(change.context_window) == "string" and change.context_window or nil
    end
    selected.waiting = selected.waiting or pending.waiting
  end
  return selected
end

---@param state table
---@param field "model"|"effort"|"service_tier"
---@return string
local function selected_setting(state, field)
  return selected_settings(state)[field]
end

---Get the model catalog loaded for the session's own provider, or nil while none is loaded.
---@param state table
---@return table[]?
local function loaded_model_catalog(state)
  if state.session and state.model_provider == state.session.provider and type(state.model_list) == "table" then
    return state.model_list
  end
end

---Parse model configuration separately from its optional queued prompt. With a catalog, the model
---is resolved by id or display label (see `model_options.resolve_command`); without one, the first
---word is taken as the model id, the next as its thinking level, and the host validates both.
---@param arguments string
---@return { model: string, effort: string? }? next_config
---@return string? prompt
---@return string? failure
local function model_command(arguments)
  if arguments == "" then return nil end
  local models = loaded_model_catalog(session.harness)
  if models then return require("forge.views.harness.model_options").resolve_command(models, arguments, true) end
  local model, remainder = arguments:match("^(%S+)%s*(.*)$")
  local effort, prompt = remainder:match("^(%S+)%s*(.*)$")
  return { model = model, effort = effort }, prompt or ""
end

---@return table
local function harness_state() return session.harness end

---@param message string
local function report_configuration_error(message)
  notifications.error("Configuration rejected: " .. message, "ForgeHarness")
end

---Cancel the root exchange independently of the selected child timeline.
---@param state table
---@param reserved? ForgeReservedStop Identity a key handler reserved for this stop before it could run.
local function cancel_exchange(state, reserved)
  local session_id = state.session and state.session.id
  if reserved and reserved.input ~= state.input then
    M.withdraw_reserved_stop(reserved)
    reserved = nil
  end
  if not session_id or state.stop_request_id then
    if reserved then M.withdraw_reserved_stop(reserved) end
    return
  end
  local epoch = state.runtime_epoch
  local operation_id = reserved and reserved.operation_id or require("forge.command").identity()
  local restore_positions = input_state.capture_stop_drafts(state, operation_id)
  local previous_control
  if reserved then previous_control = reserved.previous
  else previous_control = state.input and state.input.pause_operation_id end
  local foreground_id = state.activity and state.activity.foreground_id
  local check_run_id
  local terminals_visible
  if #(state.pending_submit or {}) == 0 and #(state.pending_handoff or {}) == 0 then
    if state.checks_running and (not foreground_id or not activity.turn_running(state)) then
      check_run_id = state.active_check_run
    elseif state.activity then
      local view = state.presentation and state.presentation.status_view
      local inventory = view and view.context and view.context.background_terminals
      terminals_visible = inventory and inventory.supported and #(inventory.terminal or {}) > 0 or nil
      if not foreground_id and (terminals_visible or not activity.busy(state)) then foreground_id = vim.NIL end
    end
  end
  if state.input then state.input.pause_operation_id = operation_id end
  state.stop_request_id = operation_id
  rpc.active.turn_cancel(session_id, { operation_id = operation_id, restore_prompt_if_no_output = true,
      foreground_id = foreground_id, check_run_id = check_run_id, runtime_epoch = epoch,
      terminals_visible = terminals_visible,
      last_foreground_id = state.activity and state.activity.last_foreground_id }, function(result, failure)
    if not state.session or state.session.id ~= session_id or state.runtime_epoch ~= epoch
      or state.stop_request_id ~= operation_id then return end
    state.stop_request_id = nil
    local outcome = result and result.outcome
    if outcome and outcome.outcome == "cancelled" and outcome.result.disposition == "retracted" then
      require("forge.views.harness.session_name").forget_opening(state, outcome.result.exchange)
    end
    if result and type(result.restored_drafts) == "table" and type(result.restored_draft_ids) == "table" then
      restore_positions(result.restored_drafts, result.restored_draft_ids)
    end
    -- The reply holds the queue as the Stop committed it. Apply it before the Stop reads as
    -- settled, because the matching `input_changed` event can arrive after this reply.
    if state.input and result and type(result.input) == "table" and type(result.input.revision) == "number" then
      input_state.receive(state, { revision = result.input.revision, snapshot = result.input })
    end
    if state.input and state.input.pause_operation_id == operation_id then
      if result and type(result.input_control_revision) == "number"
        and result.input_control_revision >= state.input.control_revision then
        state.input.control_revision = result.input_control_revision
        if type(result.input_suspended) == "boolean" then state.input.suspended = result.input_suspended end
        state.input.pause_operation_id = type(result.input_control_operation_id) == "string"
          and result.input_control_operation_id or nil
      elseif failure then
        state.input.pause_operation_id = previous_control
      end
    end
    if result and type(result.restored_drafts) == "table"
      and require("forge.views.harness.composer_draft").prepend_restored(state.composer_buf, result.restored_drafts)
      and state.input and type(result.restored_draft_ids) == "table" then
      -- The host keeps a recovery copy until the composer has the draft.
      for _, draft in ipairs(result.restored_draft_ids) do
        input_state.perform(state, { kind = "remove", id = draft.id, revision = draft.revision })
      end
    end
    if failure then notifications.error(failure, "Harness cancellation") end
    if harness_state() == state then M.render() end
  end)
end

local function picker_host(state)
  local window_list = {}
  for _, win in pairs({ state.transcript_win, state.composer_win }) do
    if win and vim.api.nvim_win_is_valid(win) then window_list[#window_list + 1] = win end
  end
  local current = vim.api.nvim_get_current_win()
  local control_win = vim.tbl_contains(window_list, current) and current or state.composer_win or state.transcript_win
  local actions = {}
  for _, key in ipairs(keymap_setup.view_keys_for("harness", "cancel")) do
    actions[#actions + 1] = {
      key = key, modes = { "n", "i" }, desc = "Cancel Harness task", input = true, label = "cancel",
      callback = function()
        picker.close(true, "user")
        if session.harness == state then cancel_exchange(state) end
      end,
    }
  end
  return {
    action_list = actions,
    status_view = state.presentation and state.presentation.status_view,
    window_list = window_list,
    control_win = control_win,
    transcript_win = state.transcript_win,
    composer_win = state.composer_win,
  }
end

---@class ForgeHarnessChoicePickerOptions
---@field empty_text? string
---@field selected_index? integer
---@field wrap_selection? boolean
---@field assign_choice_keys? boolean
---@field height_ratio? number
---@field column_headers? string[]
---@field flexible_column? integer
---@field preview? ForgeHarnessExchangePreview
---@field host? table

---@param options? ForgeHarnessChoicePickerOptions
local function open_choice_picker(state, title, subtitle, option_list, callback, options)
  options = options or {}
  local preview = options.preview
  if options.assign_choice_keys ~= false then
    for index, option in ipairs(option_list) do
      option.key = option.key or config.options.picker.choice_keys[index]
    end
  end
  picker.open({
    host = options.host or picker_host(state),
    height_ratio = options.height_ratio,
    page_list = {
      {
        id = title,
        title = title,
        subtitle = subtitle,
        column_headers = options.column_headers or { "Choice", "Details" },
        flexible_column = options.flexible_column,
        option_list = option_list,
        empty_text = options.empty_text,
        selected_index = options.selected_index,
        wrap_selection = options.wrap_selection,
      },
    },
    on_change = preview and function(context)
      local interaction = context.option and context.option.value
      preview.show(interaction and interaction.id, context.preview_height)
    end,
    on_dispose = preview and preview.close,
    on_confirm = function(result) callback(result.option.value) end,
  })
end

local function selected_agent_run(state)
  if not state.selected_agent_run_id then return nil end
  for _, run in ipairs((state.agent and state.agent.run) or {}) do
    if run.id == state.selected_agent_run_id then return run end
  end
  return nil
end

---@param buf integer
---@return string
local function composer_text(buf)
  return vim.trim(attachment.capture(buf).text)
end

---@param buffer integer?
---@return boolean
local function attachments_ready(buffer)
  if not attachment.pending(buffer) then return true end
  notifications.warn("Wait for the attachment selection to finish", "ForgeHarness")
  return false
end

---@param buf integer
local function dismiss_composer_completion(buf)
  local completion = package.loaded["blink.cmp"]
  if completion and vim.api.nvim_get_current_buf() == buf then completion.hide() end
end

---@param direction "select_prev"|"select_next"
---@return boolean handled
local function navigate_composer_completion(direction)
  local completion = package.loaded["blink.cmp"]
  if not (completion and completion.is_menu_visible()) then return false end
  completion[direction]()
  return true
end

---@param buf integer
---@param text string
local function set_composer_text(buf, text, attachments, placement)
  if not (buf and vim.api.nvim_buf_is_valid(buf)) then return end
  dismiss_composer_completion(buf)
  vim.bo[buf].modifiable = true
  local last_row = vim.api.nvim_buf_line_count(buf) - 1
  local last = vim.api.nvim_buf_get_lines(buf, last_row, last_row + 1, false)[1]
  vim.api.nvim_buf_set_text(buf, 0, 0, last_row, #last, vim.split(text, "\n", { plain = true }))
  attachment.restore(buf, attachments, placement)
end

---@param state ForgeHarnessPresentationState
local function root_model_status(state)
  local active = assert(state.session)
  local catalog = state.model_provider == active.provider and state.model_list or nil
  return require("forge.render.harness.model_status").selection(active, selected_settings(state), catalog)
end

---Format the session's selected model, including pending effort changes.
---@param state ForgeHarnessPresentationState
---@return string model_status
function M.session_model_status(state)
  local text, tier = root_model_status(state)
  local segments = require("forge.render.harness.model_status").segments(text, tier)
  return table.concat(vim.tbl_map(function(segment) return segment.text end, segments))
end

---Set the destination for editor prompts from a bound Harness session.
---@param state ForgeHarnessPresentationState
function M.activate_for_editor(state)
  session.activate_session(assert(state.session).id, M.session_model_status(state))
end

---@param code string?
---@return string
local function permission_highlight(code)
  return code and not code:find("w", 1, true) and "ForgeHarnessReadOnlyPrompt" or "ForgeHarnessPrompt"
end

---Track permission intents from the picker and composer until the owner replies.
---@param state ForgeHarnessPresentationState
---@return boolean
local function permission_waiting(state)
  if task_control.permission_pending(state) then return true end
  for _, request in ipairs(state.configuration_requests or {}) do
    if (request.change.access or request.change.sandbox_override) and state.session and request.session_id == state.session.id
      and request.runtime_epoch == state.runtime_epoch and request.generation == client.host_get_generation() then
      return true
    end
  end
  return false
end

---@return { text: string, group: string }[]
local function status_text()
  local state = harness_state()
  if state.initial_snapshot_pending or not state.session then return {} end
  local active_session = state.session
  local current_task = task_control.current(state)
  local approval = active_session.approval_mode or "ask"
  local abbreviation = state.access_abbreviation or "rxw"
  local policy_label = abbreviation .. (({ deny = "dx", allow = "ax" })[approval] or "")
    .. (state.check_editing and "ce" or "")
    .. (state.tui_test and "t" or "")
    .. (current_task and (current_task.kind == "plan" or current_task.kind == "implement")
      and current_task.auto_accept_plan and "pa" or "")
  local yolo = abbreviation == "rxwx" and approval == "allow"
    and (active_session.access or {}).sandbox == false
  local segment_list = {}
  local function append_status(text, group)
    if not text or text == "" then return end
    if #segment_list > 0 then segment_list[#segment_list + 1] = winbar.separator end
    segment_list[#segment_list + 1] = { text = text, group = group }
  end
  local function append_model(text, service_tier)
    if #segment_list > 0 then segment_list[#segment_list + 1] = winbar.separator end
    vim.list_extend(segment_list, require("forge.render.harness.model_status").segments(text, service_tier))
  end
  if yolo then append_status("YOLO", "ForgeHarnessYoloIndicator") end
  if active_session.id == session.active_session_id() then append_status("active", "ForgeStatusLabel") end
  append_status(policy_label, permission_highlight(policy_label))
  if permission_waiting(state) then append_status("change pending", "ForgeStatusHint") end
  if (active_session.access or {}).sandbox ~= false then
    append_status("sandbox", "ForgeStatusLabel")
  end
  local selected_run = selected_agent_run(state)
  local child_selection = selected_run and selected_run.selection
  if type(child_selection) == "table" and type(child_selection.provider) == "string" then
    -- Display the execution settings observed for this child.
    local child_catalog = state.model_provider == child_selection.provider and state.model_list or nil
    local child_model = child_selection.model or "default"
    local description = require("forge.render.harness.model_status").describe(
      child_catalog, child_model, child_selection.reasoning_effort)
    append_model(child_selection.provider .. " · " .. description, child_selection.service_tier)
  else
    append_model(root_model_status(state))
  end
  if selected_run then
    append_status(require("forge.render.harness.agent_summary").label(selected_run), "ForgeStatusLabel")
  end
  if state.connection_error then
    append_status(state.connection_error, "ForgeHarnessGoal")
  elseif state.sync_error then
    append_status("State unavailable: " .. state.sync_error, "ForgeHarnessGoal")
  elseif activity.unavailable_reason(state) then
    append_status("Session unavailable: " .. activity.unavailable_reason(state), "ForgeHarnessGoal")
  elseif current_task then
    append_status(task_control.label(current_task, activity.turn_awaited(state)), "ForgeHarnessGoal")
  end
  if state.configuration_error then
    append_status("Settings rejected: " .. state.configuration_error:gsub("%s+", " "), "ForgeHarnessToolFailure")
  end
  return segment_list
end

--- Write the winbar of every window that shows `state`'s transcript.
---@param state table
local function write_winbar(state)
  if not state.command_set then return end
  local active_session = not state.initial_snapshot_pending and state.session or nil
  tabline.refresh()
  local policy = active_session and state.capability and state.capability.native_compact and active_session.auto_compaction
  local right_status = context_status.segment(active_session and active_session.context_usage, policy or nil) or {}
  local speed = active_session and state.presentation and state.presentation.exchange_speed
  if speed then
    if #right_status > 0 then table.insert(right_status, 1, winbar.separator) end
    table.insert(right_status, 1, { text = speed, group = "ForgeStatusHint" })
  end
  local artifact_count = active_session and #(state.artifact or {}) or 0
  if artifact_count > 0 then
    if #right_status > 0 then table.insert(right_status, 1, winbar.separator) end
    table.insert(right_status, 1, {
      text = ("%d %s"):format(artifact_count, artifact_count == 1 and "artifact" or "artifacts"),
      group = "ForgeStatusLabel",
    })
  end
  for _, hint in ipairs(keymap_setup.view_hint_entries("harness", state.command_set, state, "queue_edit")) do
    if #right_status > 0 then right_status[#right_status + 1] = winbar.separator end
    right_status[#right_status + 1] = { text = hint.key, group = "ForgeStatusHintKey" }
    right_status[#right_status + 1] = { text = " " .. hint.label, group = "ForgeStatusHint" }
  end
  local window = {}
  if state.transcript_win then window[state.transcript_win] = true end
  for attached in pairs(state.presentation and state.presentation.views or {}) do window[attached] = true end
  local status = status_text()
  for attached in pairs(window) do
    winbar.apply(attached, "", status, right_status)
  end
  if state.composer_win and vim.api.nvim_win_is_valid(state.composer_win) then
    vim.wo[state.composer_win].winbar = ""
    local access = active_session and state.access_abbreviation
    require("forge.shared.input_gutter").apply(state.composer_win, permission_highlight(access))
  end
end

vim.api.nvim_create_autocmd("User", {
  group = vim.api.nvim_create_augroup("ForgeHarnessActiveWinbars", { clear = true }),
  pattern = "ForgeActiveSessionChanged",
  callback = function()
    for _, state in pairs(session.harness_by_id) do
      if state.transcript_buf and vim.api.nvim_buf_is_valid(state.transcript_buf)
        and state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win) then
        write_winbar(state)
      end
    end
  end,
})

function M.refresh_winbar(target_state)
  local state = target_state or harness_state()
  local active = session.active_session_status()
  if active and state.session and state.session.id == active.id and not state.initial_snapshot_pending then
    local model = M.session_model_status(state)
    if model ~= active.model_status then session.activate_session(active.id, model) end
  end
  if state.command_set then write_winbar(state) end
  render_status_hint(state)
end

---Report whether the retry key sends a queued `entry` again.
---
---The key retries a message the host marked failed or uncertain and a draft the host rejected. A
---draft still being sent is not retried, because its submission is in flight.
---@param entry table
---@return boolean
function M.retries(entry)
  if entry.local_only then return entry.draft_state ~= "pending" end
  return entry.delivery == "failed"
end

---Get the hint for the queued follow-up heading while nothing sends the queue's messages.
---
---An interrupt or a failed message pauses the queue, and nothing sends its messages until the user
---resumes it, so every frame says so, also while the stop, a compaction, or a rollback runs. A
---failed message also holds the follow-ups behind it after a newer prompt resumed delivery. The
---heading names the retry key, which retries the first failed message and otherwise resumes.
---@param state table
---@return string? hint Absent while delivery runs; empty when the retry key is unbound.
function M.paused_queue_hint(state)
  local queue = state.queue or {}
  local retry_index, held_by_failure
  for index, entry in ipairs(queue) do
    if M.retries(entry) then
      retry_index = retry_index or index
    elseif retry_index then
      held_by_failure = true
      break
    end
  end
  local suspended = state.input and state.input.suspended and #queue > 0
  if not (suspended or held_by_failure) then return nil end
  local key = require("forge.shared.keymap_setup").view_keys_for("harness", "retry_input")[1]
  if not key then return "" end
  return key .. (retry_index and " retry" or " resume")
end

---@return integer?
local function working_seconds()
  local state = harness_state()
  if not activity.busy(state) then return nil end
  return math.floor(((state.status or {}).duration_ms or 0) / 1000)
end

local function status_context(state)
  local recoverable = vim.tbl_filter(function(entry) return entry.local_only and entry.draft_state ~= "pending" end,
    state.queue or {})
  return {
    restore_recovery = state.restore_recovery, recap = state.recap, rename_status = state.rename_status,
    message_notice = diagnostic.get(state, "execution_notice", "warning"),
    status_notice = require("forge.views.harness.health").notice(state),
    turn_status = state.turn_status,
    questions = state.questions,
    can_interrupt_steering = function() return M.can_interrupt_steering(state) end,
    recoverable_drafts = #recoverable > 0
      and queue_editor.staging(state, composer_text(state.composer_buf), recoverable) or nil,
    queue_pause_hint = M.paused_queue_hint(state),
  }
end

render_status_hint = function(state)
  if state.initial_snapshot_pending then return end
  if state.composer_buf and vim.api.nvim_buf_is_valid(state.composer_buf)
    and vim.b[state.composer_buf].forge_queue_rows ~= nil then
    vim.api.nvim_buf_clear_namespace(state.composer_buf, queue_namespace, 0, -1)
    vim.b[state.composer_buf].forge_queue_rows = nil
    if state.composer_win and vim.api.nvim_win_is_valid(state.composer_win) then
      layout.resize_composer(state.composer_buf, state.composer_win)
    end
  end
  if state.presentation and state.presentation.transcript
    and state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win) then
    state.presentation.status_view:render(status_context(state), state.command_set or M.command_set())
  end
end

local function render(state)
  if picker.is_open("sessions") then require("forge.views.harness.session_picker").refresh_activity() end
  if state.initial_snapshot_pending or state.host_error or state.switching_provider then
    M.refresh_winbar(state)
    return
  end
  if not (state.transcript_buf and vim.api.nvim_buf_is_valid(state.transcript_buf)
      and state.composer_buf and vim.api.nvim_buf_is_valid(state.composer_buf)) then return end
  if not (state.session and state.session.id) then
    M.refresh_winbar(state)
    return
  end
  ---@type HarnessPresentation?
  local owner = state.presentation
  -- A presentation belongs to the host session owner that opened its documents. Another session,
  -- a new host generation, or the owner that replaced a failed one in the same host, which the
  -- snapshot reports as a new runtime epoch, holds none of them and gets a new presentation.
  if owner and (owner.session_id ~= state.session.id or owner.host_generation ~= client.host_get_generation()
      or (owner.runtime_epoch ~= nil and owner.runtime_epoch ~= state.runtime_epoch)) then
    if not owner.close({ preserve_buffer = true }) then return end
    state.presentation = nil
    owner = nil
  end
  if owner and not owner.closed then
    render_status_hint(state)
    owner.sync()
    write_winbar(state)
    return
  end
  if not (state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win)) then
    state.transcript_win = vim.fn.win_findbuf(state.transcript_buf)[1]
    if not state.transcript_win then return end
  end
  local opening_session_id, opening_generation = state.session.id, client.host_get_generation()
  local opening_epoch = state.runtime_epoch
  local opening_revision = state.timeline_revision
  local startup_attachment = state.startup_attachment
  state.startup_attachment = nil
  local function displays_session()
    return state.session ~= nil and state.session.id == opening_session_id
  end
  local function presentation_epoch()
    -- /clear reuses this view for another session. Its epoch says nothing about whether the
    -- original session still holds the document, including while its close waits to dispatch.
    local view = displays_session() and state or session.harness_by_id[opening_session_id]
    if view and view.session and view.session.id == opening_session_id then return view.runtime_epoch end
    return opening_epoch
  end
  local function owns_presentation()
    return not state.switching_provider and displays_session()
      and client.host_get_generation() == opening_generation
      and (opening_epoch == nil or state.runtime_epoch == opening_epoch)
  end
  state.presentation = require("forge.views.harness.presentation").open({
    workspace = state.session.workspace,
    show_exchange_timestamps = state.show_exchange_timestamps,
    show_sticky_prompt = state.show_sticky_prompt,
    auto_scroll_timeline = state.auto_scroll_timeline,
    startup_trace = state.startup_trace,
    attachment = startup_attachment,
    capability = function() return state.capability end,
    runtime_epoch = presentation_epoch,
    session_id = state.session.id, transcript_buffer = state.transcript_buf, composer_buffer = state.composer_buf,
    -- A presentation rebuilt behind the view binds the composer once the retired one releases it.
    transcript_window = state.transcript_win, composer_window = not state.pending_rebuild and state.composer_win or nil,
    is_alive = function() return displays_session()
      and vim.api.nvim_buf_is_valid(state.transcript_buf) and vim.api.nvim_buf_is_valid(state.composer_buf) end,
    notice = function(message) if owns_presentation() then notifications.error(message, "ForgeHarness") end end,
    status_context = function() return status_context(state), state.command_set or M.command_set() end,
    on_update = function(speed_changed)
      if speed_changed and owns_presentation() then write_winbar(state) end
      if render_observer_for_test then render_observer_for_test(vim.api.nvim_buf_get_lines(state.transcript_buf, 0, -1, false), { native = true }) end
    end,
  }, function(opened, failure)
    if not owns_presentation() then return end
    if failure then notifications.error(failure, "ForgeHarness") return end
    if state.selected_agent_run_id then
      local run_id, exchange_id = state.selected_agent_run_id, state.selected_agent_exchange_id
      opened.select_agent(run_id, function(selection_failure)
        if selection_failure and owns_presentation() and state.selected_agent_run_id == run_id
          and state.selected_agent_exchange_id == exchange_id then
          state.selected_agent_run_id, state.selected_agent_exchange_id = nil, nil
          M.render(state)
        end
      end, nil, exchange_id)
    end
    if not startup_attachment or state.timeline_revision ~= opening_revision then opened.sync() end
  end)
  M.refresh_winbar(state)
end

function M.render(target_state)
  local started = perf.timing_enabled() and perf.now() or nil
  local state = target_state or harness_state()
  if state.transcript_buf and state.session then perf.watch_view(state.transcript_buf, state.session.id) end
  render(state)
  if started then
    local fields = { elapsed_ms = perf.elapsed_ms(started), session_id = state.session and state.session.id }
    if perf.enabled("harness") then perf.event("harness", "ui.render", fields)
    else perf.diagnostic("ui.render", fields) end
  end
end

local function schedule_render(state)
  -- Transport events normally arrive on the main loop already. Coalesce their
  -- presentation work too, so a burst does not render between every queue delta.
  if state.render_pending then return end
  state.render_pending = true
  vim.schedule(function()
    state.render_pending = false
    M.render(state)
  end)
end

local function remove_approval(state, approval_id)
  for index, approval in ipairs(state.approval or {}) do
    if approval.request_id == approval_id then
      table.remove(state.approval, index)
      return true
    end
  end
  return false
end

---@param state table
local function reconcile_approval_presentation(state)
  if #(state.approval or {}) == 0 then M.forget_held_popup(state, "approval") end
  if state.dismissed_approval_id and not vim.iter(state.approval or {}):any(function(approval)
    return approval.request_id == state.dismissed_approval_id
  end) then state.dismissed_approval_id = nil end
  local instance = state.approval_instance
  if not instance or instance.host.current() then return end
  require("forge.views.harness.approval").close(instance)
  state.approval_instance = nil
  state.approval_open = false

end

---Delays before the first, second, and third retry of a failed `session.active.state.get`. A read that
---still fails after the third retry leaves its failure visible until a later read succeeds.
M.state_sync_retry_delays_ms = { 1000, 2000, 4000 }

---Answer every caller waiting on a state read of `target`, exactly once.
---@param target table
---@param result? table
---@param failure? string
function M.settle_state_sync(target, result, failure)
  local callbacks = target.state_sync_callback or {}
  target.state_sync_callback = nil
  for _, completed in ipairs(callbacks) do completed(result, failure) end
end

---Apply a callback to its owning view.
---@param target table
---@param action fun(state: ForgeHarnessPresentationState)
function M.with_state(target, action)
  return action(target)
end

---Retry a failed state read of `target` after the next delay in `state_sync_retry_delays_ms`.
---@param target table
---@param session_id string
function M.schedule_state_sync_retry(target, session_id)
  local retry = target.state_sync_retry
  if not retry or retry.session_id ~= session_id then
    retry = { session_id = session_id, attempt = 0 }
    target.state_sync_retry = retry
  end
  retry.attempt = retry.attempt + 1
  local delay = M.state_sync_retry_delays_ms[retry.attempt]
  if not delay then return end
  local attempt = retry.attempt
  vim.defer_fn(function()
    if target.state_sync_retry ~= retry or retry.attempt ~= attempt or target.host_error
      or not target.session or target.session.id ~= session_id then return end
    M.synchronize_state(nil, target)
  end, delay)
end

---@param callback? fun(result?: table, failure?: string)
---@param target_state? table
local function synchronize_state(callback, target_state)
  local synchronized_state = target_state or harness_state()
  local synchronized_session = synchronized_state.session and synchronized_state.session.id
  local synchronized_generation = client.host_get_generation()
  local synchronized_epoch = synchronized_state.runtime_epoch
  if callback then
    synchronized_state.state_sync_callback = synchronized_state.state_sync_callback or {}
    table.insert(synchronized_state.state_sync_callback, callback)
  end
  if synchronized_state.host_error then
    M.settle_state_sync(synchronized_state, nil, synchronized_state.host_error)
    M.render(synchronized_state)
    return
  end
  -- A session or owner replacement can issue its read while the previous read is outstanding.
  local pending = synchronized_state.state_sync_pending
  if pending and pending.session_id == synchronized_session and pending.host_generation == synchronized_generation
    and pending.runtime_epoch == synchronized_epoch then
    return
  end
  local observation = {
    session_id = synchronized_session, host_generation = synchronized_generation, runtime_epoch = synchronized_epoch,
  }
  synchronized_state.state_sync_pending = observation
  local invalidation = synchronized_state.state_invalidation or 0
  rpc.active.state_get(synchronized_session, {
    publication_cursor = synchronized_state.publication_cursor,
  }, function(result, request_error, error_detail)
    if synchronized_state.state_sync_pending ~= observation then return end
    synchronized_state.state_sync_pending = nil
    if client.host_get_generation() ~= synchronized_generation or not synchronized_state.session
      or synchronized_state.session.id ~= synchronized_session then
      -- The view now shows another session or host, and no read was issued for it since. Read
      -- the current one so its reconciliation still runs and waiting callers are answered.
      if synchronized_state.session and not synchronized_state.host_error then
        vim.schedule(function() synchronize_state(nil, synchronized_state) end)
      else
        M.settle_state_sync(synchronized_state, nil, "Harness session changed before its state arrived")
      end
      return
    end
    if result and result.session and result.session.id ~= synchronized_session then
      local failure = "Snapshot belongs to another conversation"
      diagnostic.set(synchronized_state, "sync_error", failure,
        { owner = synchronized_session, category = "protocol", severity = "error", recovery = "reconnect" })
      M.settle_state_sync(synchronized_state, nil, failure)
      if harness_state() == synchronized_state then M.render(synchronized_state) end
      return
    end
    if synchronized_state.runtime_epoch ~= synchronized_epoch
      and (not result or result.runtime_epoch ~= synchronized_state.runtime_epoch) then
      vim.schedule(function() synchronize_state(nil, synchronized_state) end)
      return
    end
    if result and result.session then snapshot.receive_publication(synchronized_state, result) end
    if result and invalidation ~= (synchronized_state.state_invalidation or 0) then
      vim.schedule(function() synchronize_state(nil, synchronized_state) end)
      return
    end
    if result and result.runtime_epoch == synchronized_state.runtime_epoch
      and (result.timeline_revision or 0) < (synchronized_state.timeline_revision or 0) then
      vim.schedule(function() synchronize_state(nil, synchronized_state) end)
      return
    end
    if result and result.runtime_epoch == synchronized_state.runtime_epoch
      and (result.snapshot_revision or 0) < (synchronized_state.snapshot_revision or 0) then
      vim.schedule(function() synchronize_state(nil, synchronized_state) end)
      return
    end
    if request_error or not result then
      local failure = request_error or "Harness broker returned an empty state snapshot"
      local code = error_detail and error_detail.code
      if code == "reconnect_invalid_cursor" then
        synchronized_state.publication_cursor, synchronized_state.publication_received, synchronized_state.publication_more = nil, nil, nil
      end
      diagnostic.set(synchronized_state, "sync_error", failure,
        { owner = synchronized_session, category = "snapshot", recovery = "retry",
          severity = (not request_error or error_detail and code ~= "not_admitted" and code ~= "outcome_unknown") and "error" or "info" })
      if harness_state() == synchronized_state then M.render(synchronized_state) end
      M.schedule_state_sync_retry(synchronized_state, synchronized_session)
      M.settle_state_sync(synchronized_state, nil, failure)
      return
    end
    diagnostic.set(synchronized_state, "sync_error", nil)
    synchronized_state.state_sync_retry = nil
    local state = synchronized_state
    snapshot.apply(state, result)
    if state.input and (state.input.runtime_epoch ~= state.runtime_epoch
      or state.input.host_generation ~= client.host_get_generation()) then input_state.refresh(state) end
    if result.live_publication then client.adopt_live_publication(result) end
    M.attach_transcript(state.transcript_buf, state)
    require("forge.views.harness.agent_picker").refresh()
    reconcile_approval_presentation(state)
    local elicitation = state.active_elicitation and state.active_elicitation.elicitation
    if not elicitation then
      question_presentation.reset(state)
      if state.plan_question_open then
        require("forge.views.harness.plan_question").close(state)
        state.plan_question_open = false
      end
    end
    if elicitation and state.plan_question_open and question_presentation.should_present(state) then
      require("forge.views.harness.plan_question").close(state)
      state.plan_question_open = false
    end
    if elicitation then vim.schedule(function() M.reconcile_question_presentation(state) end) end
    if #state.approval > 0 then vim.schedule(function() M.present_approval(false, state) end) end
    M.render(state)
    if result.owner_publication then
      if result.owner_publication.more then return end
    end
    M.settle_state_sync(synchronized_state, result, nil)
  end)
end



---Refresh canonical session state without interpreting command receipts as snapshots.
M.synchronize_state = synchronize_state

local function on_event(state, event, payload)
  if event == "session_readiness" then
    if payload.runtime_epoch ~= state.runtime_epoch or payload.request_id ~= state.attachment_request_id then return end
    state.execution_ready = payload.execution_ready == true
    state.startup_failure = type(payload.error) == "string" and payload.error or nil
    local settled = state.on_execution_settled
    state.on_execution_settled = nil
    if settled then settled(state.execution_ready, state.startup_failure) end
    if state.startup_trace then state.startup_trace.execution(state.execution_ready, state.startup_failure) end
    if state.startup_failure then notifications.error(state.startup_failure, "ForgeHarness") end
    M.refresh_winbar(state)
    return
  end
  if event == "publication_confirmed" then
    if snapshot.confirm_publication(state, payload) and state.publication_more then
      vim.schedule(function() synchronize_state(nil, state) end)
    end
    return
  end
  -- Rollback discards the provider context that produced the retained usage figure.
  -- Snapshot adoption keeps prior usage whenever a snapshot omits it, so the stale
  -- figure must be dropped here or it would outlive the rollback.
  if event == "interaction_rolled_back" and state.session then
    state.session.context_usage = nil
    require("forge.views.harness.session_name").forget_opening(state, payload.id)
  end
  -- A `document_changed` patch does not invalidate a state read: the read's `timeline_revision`
  -- comparison already rejects a snapshot older than the patch. Counting it would discard and
  -- reissue every read that overlaps a streamed patch.
  if event == "input_received" then
    schedule_render(state)
    return
  end
  local changes_session = event ~= "provider_event" and event ~= "input_changed"
    and event ~= "activity_changed" and event ~= "command_completed" and event ~= "document_changed"
  if event == "provider_event" then
    changes_session = payload.kind == "runtime_resolved" or payload.kind == "context_usage"
      or payload.kind == "approval_requested" or payload.kind == "approval_resolved"
      or payload.kind == "approval_cancelled" or payload.kind == "agent_updated"
  end
  if changes_session then
    state.state_invalidation = (state.state_invalidation or 0) + 1
  end
  if event == "input_changed" then input_state.receive(state, payload) return end
  if event == "activity_changed" then
    local was_busy = activity.busy(state)
    if activity.receive(state, payload.activity, payload.runtime_epoch) then
      if not activity.busy(state) then state.turn_status = nil end
      schedule_render(state)
      -- A question raised while the session read busy, such as the execution settings an
      -- automatic plan acceptance asks for while its command applies, could not open then.
      if was_busy and not activity.busy(state) then
        vim.schedule(function() M.reconcile_question_presentation(state) end)
      end
    end
    return
  end
  if event == "host_stopped" then
    local settled = state.on_execution_settled
    state.on_execution_settled = nil
    if settled then settled(false, payload.message) end
    diagnostic.set(state, "host_error", payload.message,
      { owner = tostring(client.host_get_generation()), category = "host", severity = payload.expected and "info" or "error",
        recovery = "reconnect", clear_when = "new host generation" })
    state.execution_notice = payload.message .. ". Reopen Harness to reconnect."
    state.state_sync_pending, state.state_sync_retry = nil, nil
    M.settle_state_sync(state, nil, payload.message)
    state.approval, state.active_wait, state.dismissed_approval_id, state.turn_status = {}, nil, nil, nil
    reconcile_approval_presentation(state)
    require("forge.views.harness.plan_question").close(state)
    state.ready = false
    if state.presentation and state.presentation.terminals then state.presentation.terminals.close() end
    M.refresh_winbar(state)
    return
  end
  if state.host_error then return end
  if event ~= "state_invalidated" then
    local route = require("forge.event_contract").route("session", event)
    if route == "ignore" then return end
    if route == "refresh" then synchronize_state(nil, state) return end
  end
  if event == "document_changed" then
    if payload.session_id ~= (state.session and state.session.id) then return end
    -- Timeline revisions restart with each runtime epoch, so a patch published by an earlier
    -- epoch or host would raise the revision floor above every read of the current one. The
    -- host does not stamp these fields on `document_changed` yet; the check applies once it does.
    if payload.runtime_epoch ~= nil and payload.runtime_epoch ~= state.runtime_epoch then return end
    if payload.host_generation ~= nil and payload.host_generation ~= client.host_get_generation() then return end
    if payload.revision < (state.timeline_revision or 0) then return end
    local status_revision = payload.status_revision or payload.revision
    local adopt_status = state.status_revision == nil or status_revision > state.status_revision
    state.timeline_revision = payload.revision
    if adopt_status and payload.status then
      state.status_revision = status_revision
      state.status = payload.status
    end
    if adopt_status and type(payload.checks_running) == "boolean" then
      state.checks_running = payload.checks_running
    end
    if adopt_status and payload.active_check_run ~= nil then
      if payload.active_check_run == vim.NIL then state.active_check_run = nil
      else state.active_check_run = payload.active_check_run end
    end
    local review_questions = state.active_elicitation and
      (state.active_elicitation.owner == "plan_review" or state.active_elicitation.owner == "plan_acceptance")
    if state.status.kind ~= "awaiting_input" and not (state.status.kind == "awaiting_plan_review" and review_questions) and state.plan_question_open then
      require("forge.views.harness.plan_question").close(state)
      state.plan_question_open = false
    end
    if state.status.kind == "awaiting_plan_review" and not review_questions then
      state.active_elicitation = nil
      question_presentation.reset(state)
    end
    -- A question the host raises on its own, such as automatic acceptance asking for execution
    -- settings, arrives only in the snapshot, so a status that awaits an answer the editor does
    -- not hold reads it.
    if state.status.kind == "awaiting_input" and not M.holds_question(state) then M.synchronize_state(nil, state) end
    if state.active_elicitation then vim.schedule(function() M.reconcile_question_presentation(state) end) end
    schedule_render(state)
  elseif event == "provider_event" then
    if require("forge.event_contract").route("provider", payload.kind) == "ignore" then return end
    if payload.kind == "cleanup_progress" then
      local progress = payload.data or {}
      if progress.policy == "close" then
        diagnostic.set(state, "cleanup_notice", progress.message, {
          owner = progress.operation_id, category = "cleanup",
          severity = progress.state == "timed_out" and "warning" or "info",
        })
        schedule_render(state)
      end
    elseif payload.kind == "checks_configuration_error" then
      notifications.error((payload.data or {}).error or "Fix the project check configuration", "Harness checks")
    elseif payload.kind == "turn_started" then
      recap.clear(state)
      if state.turn_status then
        state.turn_status = nil
        schedule_render(state)
      end
      local scope = payload.data and payload.data.scope
      if scope and type(scope.exchange_id) == "string" and state.session then
        local inherited = state.pending_fork_rename
        state.pending_fork_rename = nil
        local name = state.session.name or ""
        if not state.rename_request and (name == "" or name == inherited) then
          M.rename_session("", scope.exchange_id, state)
        end
      end
    elseif payload.kind == "turn_status" then
      state.turn_status = type(payload.text) == "string" and payload.text:gsub("%s+", " ") or nil
      schedule_render(state)
    elseif payload.kind == "prompt_submission" then
      schedule_render(state)
    elseif payload.kind == "approval_requested" then
      local request = payload.data or payload
      state.approval = state.approval or {}
      if not vim.iter(state.approval):any(function(approval) return approval.request_id == request.request_id end) then
        state.approval[#state.approval + 1] = request
      end
      M.refresh_winbar(state)
      vim.schedule(function() M.present_approval(false, state) end)
    elseif payload.kind == "approval_resolved" or payload.kind == "approval_cancelled" then
      local request = payload.data or payload
      remove_approval(state, request.request_id)
      reconcile_approval_presentation(state)
      M.refresh_winbar(state)
      if #state.approval > 0 then vim.schedule(function() M.present_approval(false, state) end) end
    elseif payload.kind == "agent_updated" then
      if require("forge.views.harness.agent_catalog").replace(state, payload.data or payload) then
        require("forge.views.harness.agent_picker").refresh()
      end
    elseif payload.kind == "runtime_resolved" then
      local runtime = payload.data or {}
      if not state.session or runtime.session_id ~= state.session.id then return end
      local provider_catalog = require("forge.views.harness.provider_catalog")
      local resolved_model = type(runtime.model) == "string" and runtime.model or nil
      if not state.model_catalog_bound or state.session.resolved_model ~= resolved_model then
        state.model_catalog_bound = true
        provider_catalog.invalidate_models(state)
      end
      state.session.provider_label = runtime.provider
      state.session.resolved_model = resolved_model
      M.refresh_winbar(state)
      -- A resolved runtime has a live provider session, so its catalog can now name the model.
      -- A catalog failure leaves the id in the status line; the model picker reports such failures.
      provider_catalog.models(false, function(model_list)
        if model_list then M.refresh_winbar(state) end
      end)
    elseif payload.kind == "context_usage" then
      if state.session then state.session.context_usage = payload.data or payload end
      M.refresh_winbar(state)
    elseif payload.kind == "timeline_node_updated" then
      M.refresh_winbar(state)
    elseif payload.kind == "error" then
      if type(payload.text) == "string" then
        local severity = (payload.data or {}).severity
        if severity == "error" then notifications.error(payload.text, "ForgeHarness")
        elseif severity == "info" then notifications.info(payload.text, "ForgeHarness")
        else notifications.warn(payload.text, "ForgeHarness") end
      end
    else
      error("Unhandled Harness provider event: " .. tostring(payload.kind))
    end
  elseif event == "questions_changed" then
    local questions = require("forge.views.harness.questions")
    local _, previous_required = questions.count(state)
    questions.receive(state, payload)
    local _, required_count = questions.count(state)
    if required_count > previous_required then
      state.questions_auto_pending = true
      if not M.hold_while_typing(state, "questions", function() M.present_held_prompts(state) end) then
        M.present_held_prompts(state)
      end
    end
    M.refresh_winbar(state)
    synchronize_state(nil, state)
  elseif event == "question" then
    if not question_presentation.receive(state, payload, true) then return end
    if state.plan_question_open and question_presentation.should_present(state) then
      require("forge.views.harness.plan_question").close(state)
      state.plan_question_open = false
    end
    vim.schedule(function() M.reconcile_question_presentation(state) end)
    schedule_render(state)
  elseif event == "question_updated" then
    if not question_presentation.receive(state, payload, false) then return end
    if question_presentation.should_present(state) then
      require("forge.views.harness.plan_question").close(state)
      state.plan_question_open = false
    end
    vim.schedule(function() M.reconcile_question_presentation(state) end)
    schedule_render(state)
  elseif event == "question_answered" then
    if state.plan_question_open then
      require("forge.views.harness.plan_question").close(state)
      state.plan_question_open = false
    end
    state.active_elicitation = nil
    question_presentation.reset(state)
    synchronize_state(nil, state)
  elseif event == "question_withdrawn" then
    state.active_elicitation = nil
    question_presentation.reset(state)
    synchronize_state(nil, state)
  elseif event == "plan_question" then
    state.active_plan = payload.plan or state.active_plan
    synchronize_state(nil, state)
  elseif event == "plan_question_updated" then
    state.active_plan = payload.plan or state.active_plan
    M.refresh_winbar(state)
    schedule_render(state)
  elseif event == "goal_changed" or event == "goal_continue_requested" then
    synchronize_state(nil, state)
  elseif event == "context_compacted" then
    if snapshot.apply(state, payload) then M.refresh_winbar(state) schedule_render(state) end
  elseif event == "session_configured" or event == "session_changed" then
    if snapshot.apply(state, payload.snapshot) then
      if state.input and state.input.runtime_epoch ~= state.runtime_epoch then input_state.refresh(state) end
      if state.model_catalog_bound and state.model_list_provisional then
        require("forge.views.harness.provider_catalog").models(false, function() end)
      end
      M.refresh_winbar(state)
      schedule_render(state)
    end
  elseif event == "agent_updated" then
    if require("forge.views.harness.agent_catalog").replace(state, payload) then
      require("forge.views.harness.agent_picker").refresh()
      schedule_render(state)
    end
  elseif event == "state_invalidated" then
    if payload.live_gap then input_state.refresh(state) end
    synchronize_state(nil, state)
  else
    error("Unhandled Harness session event: " .. tostring(event))
  end
end

-- A popup that takes focus while the user types receives the next letters and Enter as its
-- Keep typing deferrals on the view that owns the request.
local held_popup_order = { approval = 1, plan_question = 2, questions = 3 }
local held_popup_label = { approval = "Approval", plan_question = "Question", questions = "Question" }

---Identify the notice that announces a held popup, so it leaves when the popup opens or its
---request ends instead of at the notifier's timeout.
---@param entry {state: table, kind: string}
---@return string
local function held_notice_id(entry)
  return ("forge-harness-held-%s-%s"):format(entry.kind, tostring(entry.state))
end

---@return boolean typing Whether the editor is in a mode that takes typed text.
function M.typing_mode()
  local mode = vim.api.nvim_get_mode().mode:sub(1, 1)
  return mode == "i" or mode == "R" or mode == "c"
end

---@param state ForgeHarnessPresentationState
local function owns_focus(state)
  if session.selected_harness() ~= state then return false end
  local win = vim.api.nvim_get_current_win()
  return win == state.transcript_win or win == state.composer_win
end

---Open the selected view's next deferred request.
function M.release_held_popups()
  local state = harness_state()
  if not owns_focus(state) or M.typing_mode() or picker.is_open() then return end
  local entry = table.remove(state.held_popups or {}, 1)
  if not entry then return end
  notifications.withdraw(held_notice_id(entry))
  picker.present_from(entry.origin, entry.present)
  if #state.held_popups > 0 then
    vim.schedule(function() picker.when_idle(M.release_held_popups) end)
  end
end

vim.api.nvim_create_autocmd({ "InsertLeave", "CmdlineLeave" }, {
  group = vim.api.nvim_create_augroup("ForgeHarnessHeldPopup", { clear = true }),
  callback = function() vim.schedule(function() M.present_held_prompts() end) end,
  desc = "Open Harness popups held while the user typed",
})

---Hold `present` when the user is typing; the caller then leaves the request pending.
---@param state table
---@param kind "approval"|"plan_question"|"questions"
---@param present fun()
---@return boolean held
function M.hold_while_typing(state, kind, present)
  if not owns_focus(state) or not M.typing_mode() then return false end
  state.held_popups = state.held_popups or {}
  for _, entry in ipairs(state.held_popups) do
    if entry.state == state and entry.kind == kind then entry.present = present return true end
  end
  local entry = { state = state, kind = kind, present = present,
    origin = { win = vim.api.nvim_get_current_win(), mode = vim.fn.mode(1) } }
  state.held_popups[#state.held_popups + 1] = entry
  table.sort(state.held_popups, function(left, right) return held_popup_order[left.kind] < held_popup_order[right.kind] end)
  local key = keymap_setup.view_keys_for("harness", "reopen_question")[1]
  notifications.info(held_popup_label[kind] .. " waiting" .. (key and (" · " .. key) or ""), "ForgeHarness",
    held_notice_id(entry))
  return true
end

---Forget the `kind` popup held for `state` and withdraw its notice, because its request was
---resolved or cancelled while the user typed.
---@param state table
---@param kind "approval"|"plan_question"|"questions"
function M.forget_held_popup(state, kind)
  state.held_popups = vim.tbl_filter(function(entry)
    if entry.state ~= state or entry.kind ~= kind then return true end
    notifications.withdraw(held_notice_id(entry))
    return false
  end, state.held_popups or {})
end

---Forget the popups held for `state`, which the user opened another way.
---@param state table
---@return ForgePopupOrigin? origin Where the earliest of them interrupted the user.
local function release_held_for(state)
  local origin
  state.held_popups = vim.tbl_filter(function(entry)
    if entry.state ~= state then return true end
    origin = origin or entry.origin
    notifications.withdraw(held_notice_id(entry))
    return false
  end, state.held_popups or {})
  return origin
end

---Show the first pending approval of `target_state`, or of the active state.
---
---The view's windows may be gone, for example after `:tabclose` while the session kept its
---event subscription. Presentation then waits: the flags stay clear, so reopening the view
---presents the approval through `activate_snapshot`.
---@param reopen? boolean
---@param target_state? table
function M.present_approval(reopen, target_state)
  local state = target_state or harness_state()
  local request = state.approval and state.approval[1]
  if state.approval_open or not request or not state.session or not owns_focus(state) then return end
  if not reopen and state.dismissed_approval_id == request.request_id then return end
  local id, epoch, generation = state.session.id, state.runtime_epoch, client.host_get_generation()
  local function current()
    return state.session ~= nil and state.session.id == id and state.runtime_epoch == epoch
      and client.host_get_generation() == generation
      and vim.iter(state.approval or {}):any(function(pending) return pending.request_id == request.request_id end)
  end
  local function retry()
    if current() then M.present_approval(reopen, state) end
  end
  if M.hold_while_typing(state, "approval", retry) then return end
  if picker.is_open() then picker.when_idle(retry) return end
  local host = picker_host(state)
  local owner = type(request.execution_owner) == "table" and request.execution_owner or nil
  local child_id = owner and owner.agent_id ~= (state.session.primary_agent_id or (state.session.id .. ":agent:primary"))
    and owner.agent_id or nil
  local owner_label = "Session " .. (state.session.name or id)
  if child_id then
    local run = vim.iter((state.agent and state.agent.run) or {}):find(function(candidate) return candidate.id == child_id end)
    local name = run and (run.task_name or run.nickname or run.definition) or child_id
    local provider = request.provider
    owner_label = owner_label .. " · Agent " .. name .. (provider and (" · " .. provider) or "")
  end
  local approval_host = {
    owner_label = owner_label,
    current = current,
    interrupt = function()
      if not child_id then cancel_exchange(state) end
    end,
    transcript_win = state.transcript_win,
    window_list = host.window_list,
    control_win = host.control_win,
    resolve = function(approval_id, answer_list, callback)
      if not current() then return end
      rpc.active.approval_resolve(id, {
        approval_id = approval_id,
        answer_list = answer_list,
      }, function(_, request_error)
        if request_error then
          notifications.error(request_error, "Harness approval")
          synchronize_state(nil, state)
          callback(false)
          return
        end
        callback(true)
      end)
    end,
    ---@param reason? "user"|"programmatic"
    closed = function(reason)
      state.approval_open = false

      local still_pending = current()
      if not still_pending then state.approval_instance = nil end
      if reason == "user" then
        -- Only the user's own close hides the approval until they reopen it.
        state.dismissed_approval_id = still_pending and request.request_id or nil
      elseif still_pending then
        -- Another picker replaced the popup, so the approval returns once no picker is open.
        vim.schedule(function()
          picker.when_idle(function() M.present_approval(false, state) end)
        end)
      end
      if harness_state() == state then M.refresh_winbar() end
    end,
  }
  local previous = state.approval_instance
  if previous and not previous.host.current() then previous = nil end
  local opened, instance = pcall(require("forge.views.harness.approval").open, request, approval_host, previous)
  if not opened then
    notifications.error("Cannot show the Harness approval: " .. tostring(instance), "Harness approval")
    return
  end
  if not instance then return end
  state.approval_instance = instance
  state.dismissed_approval_id = nil
  state.approval_open = true

end

---@param force? boolean
---@param target_state? ForgeHarnessPresentationState
function M.present_plan_question(force, target_state)
  local state = target_state or harness_state()
  if not owns_focus(state) then return end
  local elicitation = state.active_elicitation and state.active_elicitation.elicitation
  if state.question_clarification or (activity.busy(state) and not force) or state.plan_question_open or not elicitation then return end
  local owner = state.active_elicitation.owner
  local accepting_plan = owner == "plan_review" or owner == "plan_acceptance"
  local owner_id = state.active_elicitation.exchange_id or state.active_elicitation.plan_id
  local session_id = state.session.id
  local epoch, generation = state.runtime_epoch, client.host_get_generation()
  local question_target = { owner = owner, id = owner_id, set_id = elicitation.question_set.id, revision = elicitation.revision }
  local draft = state.question_draft
  if draft and (draft.owner_id ~= owner_id or draft.question_set_id ~= elicitation.question_set.id
    or not vim.iter(elicitation.question_set.questions or {}):any(function(item) return item.id == draft.question_id end)) then
    state.question_draft = nil
    draft = nil
  end
  if not force and not question_presentation.should_present(state) then return end
  if picker.is_open() then return end
  local host = picker_host(state)
  -- A view closed with `q` keeps its subscription but has no window to anchor the picker; the
  -- question stays unpresented until the view reopens.
  if #host.window_list == 0 then return end
  -- The picker opens in the current tab. A plan acceptance can publish its questions before
  -- the review's reply closes that tab and returns focus to Harness.
  if not force and not vim.tbl_contains(vim.api.nvim_tabpage_list_wins(0), host.control_win) then return end
  if not force and M.hold_while_typing(state, "plan_question", function()
    M.reconcile_question_presentation(state)
  end) then return end
  local function same_owner()
    return state.session ~= nil and state.session.id == session_id and state.runtime_epoch == epoch
      and client.host_get_generation() == generation
  end
  local function current()
    local held = state.active_elicitation
    local shown = held and held.elicitation
    return same_owner() and held and held.owner == owner
      and (held.exchange_id or held.plan_id) == owner_id and shown
      and shown.question_set.id == elicitation.question_set.id and shown.revision == elicitation.revision
  end
  ---Send one answer or skip, and adopt the question set that remains open after it.
  local function settle_question(method, params, callback)
    if not current() then return end
    params.target = question_target
    method(session_id, params, function(result, request_error, detail)
      if not same_owner() or state.active_elicitation and not current() then return end
      if request_error then
        if accepting_plan and state.execution_notice == "Submitting answers" then
          state.execution_notice = nil
          M.render(state)
        end
        notifications.error(request_error, "Harness question")
        callback(nil, request_error, detail)
        return
      end
      state.active_plan = result.active_plan or state.active_plan
      local remaining = result.active_elicitation ~= vim.NIL and result.active_elicitation or nil
      question_presentation.receive(state, remaining, false)
      -- The reply that settles the last review question reports an acceptance the paused task
      -- only recorded; the review's decision reply stayed silent while these questions waited.
      if not remaining and accepting_plan then
        if state.execution_notice == "Submitting answers" then state.execution_notice = nil end
        task_control.report_recorded_acceptance(state, nil)
      end
      callback(remaining and remaining.elicitation)
    end)
  end
  question_presentation.mark_presented(state)
  state.plan_question_open = true
  require("forge.views.harness.plan_question").open(elicitation, {
    state = state,
    current = current,
    focused = function() return owns_focus(state) end,
    picker_host = host,
    transcript_win = state.transcript_win,
    window_list = host.window_list,
    control_win = host.control_win,
    allow_ask = true,
    continue_on_last_answer = accepting_plan,
    clarification_draft = draft,
    prompt_target = function(current, question)
      return {
        kind = "turn", session = state, session_id = session_id, workspace = state.session.workspace or vim.fn.getcwd(),
        question_id = question.id, revision = current.revision,
        is_current = function()
          local shown = state.active_elicitation and state.active_elicitation.elicitation
          return shown and shown.revision == current.revision
            and shown.question_set.id == current.question_set.id
        end,
      }
    end,
    answer = function(params, callback) settle_question(rpc.active.question_answer, params, callback) end,
    skip = function(params, callback) settle_question(rpc.active.question_skip, params, callback) end,
    ask = function(params)
      state.plan_question_open = false
      local authored = params.draft or { text = params.text, attachments = {} }
      prompt_history.record(authored, state)
      local pending_draft = { owner_id = owner_id, question_set_id = elicitation.question_set.id,
        question_id = params.question_id, option_label = params.option_label, text = params.text, authored = authored }
      state.question_draft = pending_draft
      state.question_clarification = pending_draft
      input_state.submit(state, question_presentation.clarification_text(authored.text, params.option_label),
        authored.attachments, "auto", nil, function(failure)
        if not failure and state.question_draft == pending_draft then state.question_draft = nil end
        question_presentation.reset(state)
        -- The clarification suppresses plan-question popups only until this read settles, whether
        -- it succeeds or not; a failed read must not disable the popups for the session's life.
        synchronize_state(function(_, sync_failure)
          if state.question_clarification ~= pending_draft then return end
          state.question_clarification = nil
          if not sync_failure then M.reconcile_question_presentation(state) end
        end, state)
      end, nil, vim.tbl_extend("force", question_target, { question_id = params.question_id }))
    end,
    pending = function()
      state.execution_notice = "Submitting answers"
      M.render(state)
    end,
    continue = function()
      state.plan_question_open = false
      state.execution_notice = nil
      rpc.active.question_continue(session_id, { target = question_target }, function(_, request_error, error_detail)
        if not state.session or state.session.id ~= session_id or state.runtime_epoch ~= epoch
          or client.host_get_generation() ~= generation then return end
        if request_error and not (error_detail and error_detail.code == "turn_cancelled") then
          notifications.error(request_error, "Planning continuation")
        end
        M.render(state)
      end)
    end,
    closed = function()
      state.plan_question_open = false
      M.render(state)
    end,
  })
end

---Open the pending question when current state allows it, and do nothing otherwise.
---
---Idempotent: it decides from the held question, whether this view already presented it, the
---session's activity, a Harness window in the current tab, and typing mode, so every state change
---and focus change that can lift a blocker calls it. Only a successful open marks the question
---presented, so a deferral leaves it for the next call.
---@param state table
function M.reconcile_question_presentation(state)
  if not state.session or state.plan_question_open or state.question_clarification then return end
  if not question_presentation.should_present(state) then return end
  M.present_plan_question(false, state)
end

vim.api.nvim_create_autocmd({ "WinEnter", "BufEnter", "TabEnter" }, {
  group = vim.api.nvim_create_augroup("ForgeHarnessQuestionPresentation", { clear = true }),
  callback = function()
    vim.schedule(function()
      require("forge.views.harness.approval").leave_tab()
      require("forge.views.harness.plan_question").leave_tab()
      require("forge.views.harness.questions").leave_tab()
      M.present_held_prompts()
    end)
  end,
  desc = "Open a deferred Harness question when its view regains focus",
})

---Report whether the editor holds an approval or question it can present.
---@param state table
---@return boolean
function M.holds_question(state)
  -- The questions snapshot also keeps answered and withdrawn questions as history; only a pending
  -- one awaits the user.
  return #(state.approval or {}) > 0
    or require("forge.views.harness.questions").count(state) > 0
    or (state.active_elicitation ~= nil and state.active_elicitation.elicitation ~= nil)
end

---@param synchronized? boolean the state was just read, so a missing question is final
function M.reopen_question(synchronized, target_state)
  local state = target_state or harness_state()
  local held_origin = release_held_for(state)
  -- A popup the user opens while it is held returns, like a released one, to where it interrupted.
  if held_origin then
    picker.present_from(held_origin, function() M.reopen_question(synchronized, state) end)
    return
  end
  if #(state.approval or {}) > 0 then
    M.present_approval(true, state)
    return
  end
  -- Only a pending question takes this branch: the questions picker opens nothing for history
  -- alone, so a resolved question must not hide the plan question below.
  if require("forge.views.harness.questions").count(state) > 0 then
    require("forge.views.harness.questions").open(state, picker_host(state))
    return
  end
  if not (state.active_elicitation and state.active_elicitation.elicitation) then
    if not synchronized and state.status and state.status.kind == "awaiting_input" then
      -- The status says a question waits, but this editor never received it: read the host's.
      M.synchronize_state(function(_, failure)
        if failure then notifications.warn(failure, "ForgeHarness") return end
        if harness_state() == state then M.reopen_question(true, state) end
      end, state)
      return
    end
    notifications.warn("No Harness approval or question awaits feedback", "ForgeHarness")
    return
  end
  M.present_plan_question(true, state)
end

---@param text string
begin_request = function(text, from_composer, attachments, captured_prompt, queue_entry, delivery_text, completed, target_state)
  local state = target_state or harness_state()
  local context
  if from_composer then
    local failure
    if captured_prompt then context = captured_prompt.context
    elseif state.presentation then context, failure = state.presentation.capture_prompt()
    else failure = "Harness composer is not ready" end
    if not context then
      if completed then completed(failure) else notifications.error(failure, "ForgeHarness") end
      return
    end
  end
  recap.clear(state)
  if from_composer then dismiss_composer_completion(state.composer_buf) end
  prompt_submission.start(state, {
    text = text, attachments = attachments, context = context, delivery_text = delivery_text,
    source = captured_prompt and captured_prompt.source,
    changedtick = captured_prompt and captured_prompt.changedtick,
    queue_entry = queue_entry,
  }, function(_, failure)
    if completed then completed(failure) end
    M.refresh_winbar()
  end)
end

---@class ForgeReservedStop
---@field input table Input projection whose queue control names the stop.
---@field operation_id string Identity the stop request will carry.
---@field previous? string Queue control the projection named before the reservation.

---Name a stop at the moment its key is pressed, for a stop whose request runs a step later.
---
---A prompt submitted between the key and the request reads the queue control when its own key is
---pressed. Without the reservation it named the control from before the stop, and the host kept it
---in the queue that the stop paused.
---@return ForgeReservedStop?
function M.reserve_stop()
  local state = harness_state()
  local input = state.input
  if not input or state.host_error or state.selected_agent_run_id
    or state.stop_request_id
    or not (state.session and state.session.id) then
    return nil
  end
  local reserved = { input = input, operation_id = require("forge.command").identity(),
    previous = input.pause_operation_id }
  input.pause_operation_id = reserved.operation_id
  return reserved
end

---Return the queue control to what it named before a reserved stop that never ran.
---@param reserved ForgeReservedStop
function M.withdraw_reserved_stop(reserved)
  if reserved.input.pause_operation_id == reserved.operation_id then
    reserved.input.pause_operation_id = reserved.previous
  end
end

---@param reserved? ForgeReservedStop
---@return nil
function M.cancel_turn(reserved)
  if type(reserved) ~= "table" or type(reserved.operation_id) ~= "string" then reserved = nil end
  local state = harness_state()
  if state.host_error or state.selected_agent_run_id then
    if reserved then M.withdraw_reserved_stop(reserved) end
    if state.host_error then M.render(state) return end
    notifications.warn("Return to Main to stop the parent turn.", "Agents")
    return
  end
  cancel_exchange(state, reserved)
end

---Read the host's interrupt availability for the visible root foreground.
---@param state ForgeHarnessPresentationState
---@return boolean
function M.can_interrupt_steering(state)
  return not state.selected_agent_run_id and not state.stop_request_id
    and state.presentation ~= nil and state.presentation.can_interrupt_steering == true
end

---Interrupt the observed root turn and give its pending steering first delivery.
function M.interrupt_turn()
  local state = harness_state()
  if not state.session or state.selected_agent_run_id or state.host_error then return end
  rpc.active.turn_interrupt(state.session.id, {}, function(_, failure)
    if failure then notifications.error(failure, "Harness interrupt") end
  end)
end
function M.compact(completed)
  local capability = harness_state().capability
  if not capability or capability.native_compact ~= true then
    notifications.warn("The current provider does not support manual context compaction", "ForgeHarness")
    return
  end
  M.task_transition({ action = "compact" }, nil, completed, rpc.active.compact)
end


---@param name string
---@param opening_exchange_id? string
function M.rename_session(name, opening_exchange_id, target_state)
  local state = target_state or harness_state()
  require("forge.views.harness.session_name").rename(state, name, opening_exchange_id, function()
    M.refresh_winbar(state)
  end)
end

function M.open_rename_session()
  local state = harness_state()
  if not state.session or not state.session.id then
    M.report_uninitialized(state, "ForgeHarness")
    return
  end
  local session_id, epoch = state.session.id, state.runtime_epoch
  require("forge.infra.popup_window").incremental_input({
    title = "Rename session", default = "", confirm_keys = keymap_setup.view_keys_for("harness", "submit"),
  }, function(name)
    if name == nil or not state.session or state.session.id ~= session_id or state.runtime_epoch ~= epoch then return end
    M.rename_session(name, nil, state)
  end)
end

---Send the question that opened an aside as the aside's first input.
---
---The host holds the input until the aside's provider fork is ready, so the question is
---submitted as soon as the aside's view is bound to its session.
---@param aside_state table
---@param aside_session_id string?
---@param prompt ForgePromptDraft
local function submit_aside_prompt(aside_state, aside_session_id, prompt)
  local input = aside_state.input
  if not (aside_session_id and input and input.session_id == aside_session_id) then
    -- The aside's view did not bind to its session, so no view exists to queue the question in.
    notifications.warn("The aside's tab could not be opened, so its question was not sent. "
      .. "Resume the aside from /sessions and ask again: " .. prompt.text, "Harness aside")
    return
  end
  input_state.submit(aside_state, prompt.text, prompt.attachments, "auto")
end

---@class ForgeHarnessForkOptions
---@field aside_prompt ForgePromptDraft? Opens the fork as an aside and sends this draft to it.
---@field exchange_id? string Exchange owning the selected historical turn.
---@field turn_id? string Settled turn supplying the fork cutoff.
---@field restore_draft? fun(): boolean Returns the submitted `/fork` or `/btw` command to the
---  composer when the fork is refused, from `composer_draft.take`.

---Clear a session command and retain its draft for a refused opening.
---@param state ForgeHarnessPresentationState
---@return fun(): boolean
local function take_session_command(state)
  local composer = assert(state.composer_buf)
  local session_id = state.session and state.session.id
  return require("forge.views.harness.composer_draft").take(composer,
    vim.api.nvim_buf_get_lines(composer, 0, -1, false), attachment.capture(composer).attachments,
    function() return state.session ~= nil and state.session.id == session_id and state.composer_buf == composer end)
end

---Reserve an editable destination while the provider forks the current session.
---@param name? string
---@param options? ForgeHarnessForkOptions
function M.fork_session(name, options, target_state)
  local aside_prompt = options and options.aside_prompt
  local restore_draft = options and options.restore_draft or function() return false end
  local state = target_state or harness_state()
  local active_session = state.session
  if not (active_session and active_session.id) then
    restore_draft()
    notifications.error("No active Harness session to fork", "ForgeHarness")
    return
  end
  local capability = state.capability or {}
  local supported = capability.native_fork == true
    or (not (options and options.turn_id) and session_fork.supported(capability))
  if not supported then
    restore_draft()
    notifications.warn("The current provider does not support session fork", "ForgeHarness")
    return
  end
  local id, epoch = active_session.id, state.runtime_epoch
  session_fork.open(id, {
    name = name,
    aside = aside_prompt and true or nil,
    exchange_id = options and options.exchange_id,
    turn_id = options and options.turn_id,
    workspace = active_session.workspace,
    source_state = state,
    current = function() return state.session ~= nil and state.session.id == id and state.runtime_epoch == epoch end,
    refused = function() restore_draft() end,
    opened = function(fork_state, result)
      if aside_prompt then submit_aside_prompt(fork_state, result.session.id, aside_prompt) end
    end,
  })
end

function M.open_timeline_entry()
  local state = harness_state()
  if vim.api.nvim_get_current_buf() ~= state.transcript_buf then return end
  if not state.presentation then return end
  local workspace = state.session and state.session.workspace
  if require("forge.shared.diff_jump").open_diff_line(state.presentation.transcript, workspace) then return end
  state.presentation.activate(function(action, captured)
    if state.presentation.open_output(action, captured, workspace) then return end
    if action.kind == "historical_questions" then
      require("forge.views.harness.questions").open_saved(picker_host(state), action.questions)
    elseif action.kind == "question" then
      for _, question in ipairs((state.questions or {}).questions or {}) do
        if question.id == action.question_set_id then
          state.question_show_history = question.resolution.kind ~= "pending"
          state.question_picker_resume = nil
          require("forge.views.harness.questions").open(state, picker_host(state), question.id)
          return
        end
      end
      local elicitation = state.active_elicitation and state.active_elicitation.elicitation
      if elicitation and elicitation.question_set and elicitation.question_set.id == action.question_set_id then
        M.present_plan_question(true)
      else
        state.presentation.toggle_heading(vim.api.nvim_get_current_win())
      end
    elseif action.kind == "session" then session_navigation.open_parent(action.session_id)
    elseif action.kind == "agent" then M.select_agent(action.run_id, "follow")
    elseif action.kind == "agent_exchange" then M.select_agent_exchange(action.session_id, action.exchange_id)
    elseif action.kind == "url" then
      require("forge.views.harness.source_actions").open_link(state.session.workspace, action.url, action.column)
    elseif action.kind == "suggestion" then
      local presentation = state.presentation
      require("forge.shared.suggestion").confirm_apply(state.session.workspace, action.edit, {
        refresh = function(applied)
          presentation.refresh_suggestion(action.edit.path, applied and captured.target or nil)
        end,
      })
    elseif action.kind == "declaration" then
      rpc.session.plan_declaration_get(state.session.id, action, function(snapshot, failure)
        if failure then notifications.error(failure, "Plan declaration") return end
        vim.cmd("tabnew")
        local declaration_buffer = vim.api.nvim_get_current_buf()
        vim.api.nvim_buf_set_name(declaration_buffer, ("PlanDeclaration://%s/%d/%s/%s"):format(
          action.plan_id, action.revision, action.baseline and "baseline" or "proposed", action.path)
          .. "#" .. declaration_buffer)
        vim.api.nvim_buf_set_lines(declaration_buffer, 0, -1, false, vim.split(snapshot.text, "\n", { plain = true }))
        vim.bo[declaration_buffer].buftype = "nofile"
        vim.bo[declaration_buffer].bufhidden = "wipe"
        vim.bo[declaration_buffer].swapfile = false
        vim.bo[declaration_buffer].filetype = vim.filetype.match({ filename = action.path }) or ""
        vim.bo[declaration_buffer].modifiable = false
        vim.bo[declaration_buffer].readonly = true
        vim.wo.winbar = ("Plan declaration • revision %d • %s"):format(action.revision, action.path)
        vim.api.nvim_win_set_cursor(0, { math.max(1, math.min(action.line or 1, vim.api.nvim_buf_line_count(0))), 0 })
        vim.keymap.set("n", control_keys.close, "<Cmd>tabclose<CR>", { buffer = declaration_buffer, silent = true, desc = "Close declaration" })
      end)
    elseif action.kind == "file" then
      require("forge.views.harness.source_actions").open_file(state.session.workspace, action)
    elseif action.kind == "plan" then
      local session_id, generation = state.session.id, client.host_get_generation()
      rpc.session.plan_get(session_id, { plan_id = action.plan_id, revision = action.revision }, function(plan, failure)
        if not state.session or state.session.id ~= session_id or client.host_get_generation() ~= generation then return end
        if failure then notifications.error(failure, "Harness artifact") return end
        require("forge.views.plan_review").open(plan)
      end)
    end
  end)
end

function M.open_replan_picker()
  local state = harness_state()
  task_control.plans(state, picker_host(state), false, M.task_transition)
end

---Open one artifact's review, or explain why a plan still being drafted has none yet.
---@param state table
---@param artifact { id: string, state?: string }
---@param revision? integer
function M.open_artifact(state, artifact, revision)
  if artifact.state == "generating" or artifact.state == "configuring_checks" then
    notifications.info("This plan is still being drafted; it opens once a revision is submitted", "Harness artifact")
    return
  end
  local session_id, generation = state.session.id, client.host_get_generation()
  rpc.session.plan_get(session_id, { plan_id = artifact.id, revision = revision }, function(plan, failure)
    if not state.session or state.session.id ~= session_id or client.host_get_generation() ~= generation then return end
    if failure then notifications.error(failure, "Harness artifact") return end
    require("forge.views.plan_review").open(plan)
  end)
end

---@param state ForgeHarnessPresentationState
local function browse_artifacts(state)
  local session_id, generation = state.session.id, client.host_get_generation()
  local artifact_list = vim.deepcopy(state.artifact or {})
  local current_id = state.active_plan and state.active_plan.id
  table.sort(artifact_list, function(left, right)
    if (left.id == current_id) ~= (right.id == current_id) then return left.id == current_id end
    return (left.updated_at_ms or 0) > (right.updated_at_ms or 0)
  end)
  local option_list = vim.tbl_map(function(artifact)
    local title = artifact.title and artifact.title ~= "" and artifact.title or "[unnamed plan]"
    return { label = title, detail = artifact.state or "unknown", value = artifact }
  end, artifact_list)
  open_choice_picker(state, "Select Artifact", nil, option_list, function(artifact)
    if not artifact or not state.session or state.session.id ~= session_id
      or client.host_get_generation() ~= generation then return end
    M.open_artifact(state, artifact)
  end, { empty_text = "This session has no artifacts." })
end

function M.open_artifact_picker(target_state)
  local state = target_state or harness_state()
  -- A plan awaiting review opens directly, also while its task is paused after a restart.
  local active = state.active_plan
  if active and active.state == "awaiting_review"
    and not (state.status and state.status.kind == "awaiting_plan_review") then
    M.open_artifact(state, active)
    return
  end
  if state.presentation and state.status and state.status.kind == "awaiting_plan_review" then
    local session_id, generation = state.session.id, client.host_get_generation()
    state.presentation.status_action(function(action)
      rpc.session.plan_get(session_id, { plan_id = action.plan_id, revision = action.revision }, function(plan, failure)
        if not state.session or state.session.id ~= session_id or client.host_get_generation() ~= generation then return end
        if failure then notifications.error(failure, "Harness artifact") return end
        require("forge.views.plan_review").open(plan)
      end)
    end)
    return
  end
  browse_artifacts(state)
end

---@class ForgeRollbackInteraction
---@field id string
---@field ordinal integer
---@field prompt string
---@field opening? ForgeExchangeOpening
---@field state "queued"|"running"|"complete"|"failed"|"cancelled"|"interrupted"
---@field checkpoint_before? string
---@field elapsed_ms? integer
---@field edits? { file_count: integer, additions: integer, deletions: integer }
---@field rollback_unavailable? string Why the host cannot roll back starting with this interaction.
---@field task_command? string The `/goal` or `/plan` command a rollback of this task start returns.

---Put `text` in the composer and focus it for an immediate follow-up.
---
---`composer_free`, from `composer_draft.observe`, marks a restoration that completes long after the
---user acted, such as a rollback: it then writes only into a composer that holds no newer work,
---and moves the cursor only when the composer is already the current window, so a user who moved
---on keeps both their text and their window.
---@param text string
---@param composer_free? fun(): boolean
---@return boolean restored
local function restore_composer_prompt(text, composer_free, target_state)
  local state = target_state or harness_state()
  if composer_free then
    if not composer_free() then return false end
    set_composer_text(state.composer_buf, text)
    if state.composer_win and vim.api.nvim_win_is_valid(state.composer_win) then
      layout.resize_composer(state.composer_buf, state.composer_win)
      if vim.api.nvim_get_current_win() == state.composer_win then
        local line_list = vim.api.nvim_buf_get_lines(state.composer_buf, 0, -1, false)
        vim.api.nvim_win_set_cursor(state.composer_win, { math.max(1, #line_list), #(line_list[#line_list] or "") })
      end
    end
    return true
  end
  set_composer_text(state.composer_buf, text)
  layout.resize_composer(state.composer_buf, state.composer_win)
  vim.schedule(function()
    if not (state.composer_buf and vim.api.nvim_buf_is_valid(state.composer_buf)
      and state.composer_win and vim.api.nvim_win_is_valid(state.composer_win))
    then
      return
    end
    local line_list = vim.api.nvim_buf_get_lines(state.composer_buf, 0, -1, false)
    local last_line = line_list[#line_list] or ""
    vim.api.nvim_set_current_win(state.composer_win)
    vim.api.nvim_win_set_cursor(state.composer_win, { math.max(1, #line_list), #last_line })
    vim.cmd("startinsert!")
  end)
  return true
end

---Report a rollback failure and keep it in `:messages`.
---
---The notice fades, and a rollback the user confirmed must still explain afterwards why nothing
---changed, so the failure also enters message history.
---@param message string
---@param title? string
local function report_undo_failure(message, title)
  notifications.error(message, title or "Harness undo")
  pcall(vim.api.nvim_echo, { { (title or "Harness undo") .. ": " .. tostring(message), "ErrorMsg" } }, true, {})
end

---Confirm a files restore from its preview.
---
---Preparing the preview collects a running turn, because the preview compares the workspace with
---the closing checkpoint that only a settled exchange writes, so `stopped_turn` marks a preview
---prepared over a running turn and its Cancel says the turn already stopped.
---@param preview table
---@param interaction? ForgeRollbackInteraction
---@param stopped_turn? boolean
---@param selection? { exchange_id: string, latest_exchange_id: string }
local function confirm_restore_preview(preview, interaction, stopped_turn, selection)
  local state = harness_state()
  local session_id, generation = state.session.id, client.host_get_generation()
  local function current()
    return harness_state() == state and state.session and state.session.id == session_id
      and client.host_get_generation() == generation
  end
  local file_count = tonumber(preview.files) or 0
  local description = { ("%d %s will be restored."):format(file_count, file_count == 1 and "file" or "files"),
    "Git’s index will not change." }
  for _, warning in ipairs(preview.warnings or {}) do description[#description + 1] = warning end
  local choices = {
    { label = "Cancel", value = "cancel", detail = stopped_turn
      and "Keep files and history; the running turn was already stopped to compute this preview" or nil },
    { label = (preview.warning_count or 0) > 0 and "Restore anyway" or "Restore", value = "restore" },
  }
  if preview.next_offset then
    choices[#choices + 1] = { label = "More warnings", value = "more" }
  end
  open_choice_picker(state, "Restore checkpoint", table.concat(description, "\n"), choices, function(choice)
    if not current() or choice == "cancel" or not choice then return end
    if choice == "more" then
      rpc.active.exchange_rollback_preview(session_id, { preview_id = preview.preview_id, offset = preview.next_offset }, function(page, err)
        if not current() then return end
        if err then report_undo_failure(err) return end
        confirm_restore_preview(page, interaction, stopped_turn, selection)
      end)
      return
    end
    if state.restore_applying then return end
    -- A preview without an interaction undoes the last file restore and changes no conversation.
    local operation = { scope = interaction and "workspace" or "files" }
    state.restore_applying = operation
    render_status_hint(state)
    local composer_free = state.composer_buf and vim.api.nvim_buf_is_valid(state.composer_buf)
      and require("forge.views.harness.composer_draft").observe(state.composer_buf) or function() return false end
    rpc.active.exchange_rollback_apply(session_id, { preview_id = preview.preview_id }, function(_, err)
      if state.restore_applying ~= operation then return end
      state.restore_applying = nil
      render_status_hint(state)
      if not (state.session and state.session.id == session_id and client.host_get_generation() == generation) then return end
      synchronize_state(nil, state)
      if harness_state() ~= state then
        if not err and interaction then
          M.restore_rolled_back_prompt(interaction, composer_free, state)
        end
        return
      end
      if err then
        report_undo_failure(err)
        if err:find("preview is stale", 1, true) and selection then
          rpc.active.exchange_rollback_prepare(session_id, selection, function(refreshed, failure)
            if not current() then return end
            if failure then report_undo_failure(failure) return end
            confirm_restore_preview(refreshed, interaction, stopped_turn, selection)
          end)
        end
        return
      end
      if interaction then M.restore_rolled_back_prompt(interaction, composer_free) end
    end)
  end)
end

---Name the composer text that recreates a rolled-back exchange, or nil when the user wrote none.
---
---A goal or plan start returns as the command that started it, `/goal <objective>` or
---`/plan <request>`, which the host names as `task_command` because only it holds a plan's
---request. Other task starts and continuations carry Harness-authored instructions, which the
---user never typed and the next task transition regenerates.
---@param interaction ForgeRollbackInteraction
---@return string?
function M.rolled_back_prompt(interaction)
  if type(interaction.task_command) == "string" and interaction.task_command ~= "" then
    return interaction.task_command
  end
  if require("forge.render.harness.exchange_opening").notice(interaction.opening) then return nil end
  return interaction.prompt or ""
end

---Return a rolled-back exchange's input to the composer when the user wrote it.
---
---A native rewind can take seconds, so `composer_free` (from `composer_draft.observe` when the user
---confirmed the rollback) keeps the prompt out of a composer that now holds newer work.
---@param interaction ForgeRollbackInteraction
---@param composer_free? fun(): boolean
function M.restore_rolled_back_prompt(interaction, composer_free, state)
  local prompt = M.rolled_back_prompt(interaction)
  if not prompt then return end
  if not restore_composer_prompt(prompt, composer_free, state) and composer_free
    and prompt ~= "" then
    notifications.warn("The rolled-back prompt was not restored because the composer holds newer text",
      "Harness undo")
  end
end

---@param first_removed ForgeRollbackInteraction
---@param latest_exchange_id string
---@param retained_ordinal? integer
local function confirm_rollback(first_removed, latest_exchange_id, retained_ordinal)
  local state = harness_state()
  local session_id, generation = state.session.id, client.host_get_generation()
  if state.restore_applying then return end
  -- Both scopes collect active execution before they change anything, and leave the task paused.
  -- Conversation only collects on confirmation; a files rollback collects to compute its preview.
  local busy = activity.busy(state)
  local choices = {
    { label = "Cancel", value = "cancel" },
    { label = "Conversation only", detail = (busy and "Stops the running turn. " or "") .. "Keep all current files",
      value = "conversation" },
  }
  if first_removed.checkpoint_before and not state.no_checkpoint then
    choices[#choices + 1] = { label = "Conversation and files",
      detail = (busy and "Stops the running turn to preview the files. " or "")
        .. ("Restore files from before Exchange %s"):format(first_removed.ordinal),
      value = "workspace" }
  end
  local title = retained_ordinal and ("Roll back after Exchange %s"):format(retained_ordinal)
    or "Roll back to the start"
  local selection = { exchange_id = first_removed.id, latest_exchange_id = latest_exchange_id }
  open_choice_picker(state, title, "Choose what to roll back", choices, function(choice)
    if harness_state() ~= state or not state.session or state.session.id ~= session_id
      or client.host_get_generation() ~= generation then return end
    if not choice or choice == "cancel" or state.restore_applying then return end
    if choice == "workspace" then
      rpc.active.exchange_rollback_prepare(session_id, selection, function(preview, err)
        if harness_state() ~= state or not state.session or state.session.id ~= session_id
          or client.host_get_generation() ~= generation then return end
        if err then report_undo_failure(err) return end
        confirm_restore_preview(preview, first_removed, busy, selection)
      end)
      return
    end
    if choice ~= "conversation" then return end
    local operation = { scope = "conversation" }
    state.restore_applying = operation
    render_status_hint(state)
    local composer_free = state.composer_buf and vim.api.nvim_buf_is_valid(state.composer_buf)
      and require("forge.views.harness.composer_draft").observe(state.composer_buf) or function() return false end
    local rollback = vim.tbl_extend("force", selection, { scope = "conversation" })
    M.task_transition({ action = "undo", rollback = rollback }, nil, function(applied, failure)
      if state.restore_applying ~= operation then return end
      state.restore_applying = nil
      render_status_hint(state)
      -- The task command already showed the failure as a notice; message history keeps it.
      if not applied and failure then
        pcall(vim.api.nvim_echo, { { "Harness undo: " .. tostring(failure), "ErrorMsg" } }, true, {})
      end
      if not applied or not state.session or state.session.id ~= session_id
        or client.host_get_generation() ~= generation then return end
      M.restore_rolled_back_prompt(first_removed, composer_free, state)
    end)
  end)
end

local function open_exchange_picker(state, title, option_list, selected_index, empty_text, choose)
  open_choice_picker(state, title, nil, option_list, choose, {
    empty_text = empty_text,
    selected_index = selected_index,
    wrap_selection = false,
    assign_choice_keys = false,
    height_ratio = 0.3,
    column_headers = { "Time", "Checkpoint", "Details" },
    flexible_column = 3,
    preview = state.presentation and state.presentation.exchange_preview
      and state.presentation.exchange_preview(state.transcript_win),
  })
end

---Open a picker that forks at the exact selected provider turn.
---@param restore_draft? fun(): boolean
function M.open_fork_at_picker(restore_draft)
  local state = harness_state()
  local session_id = state.session and state.session.id
  if not session_id then
    if restore_draft then restore_draft() end
    return
  end
  if not (state.capability and state.capability.native_fork == true) then
    if restore_draft then restore_draft() end
    notifications.warn("The current provider does not support session fork", "ForgeHarness")
    return
  end
  session_fork.pick_exchange({
    id = session_id,
    host = function() return picker_host(state) end,
    current = function()
      return harness_state() == state and state.session and state.session.id == session_id
    end,
    preview = function()
      return state.presentation and state.presentation.exchange_preview
        and state.presentation.exchange_preview(state.transcript_win)
    end,
    refused = restore_draft,
    choose = function(destination)
      M.fork_session(nil, { exchange_id = destination.id, turn_id = destination.turn_id, restore_draft = restore_draft })
    end,
  })
end

---Open interaction history before choosing a rollback scope.
---
---Each exchange row names the last exchange to keep. The host takes the first exchange to remove,
---which also supplies the file checkpoint and the prompt to return to the composer.
---@param recovery? table restore journal status from `session.active.exchange.recovery`
---@param refused fun() puts the `/undo` command back when no list opens
local function open_exchange_undo_picker(recovery, refused)
  local state = harness_state()
  -- Every rollback rewinds the provider conversation natively; Harness never replays history.
  if not (state.capability and state.capability.native_conversation_rewind == true) then
    notifications.warn("Conversation rollback is unsupported: the current provider cannot rewind its conversation", "Harness undo")
    refused()
    return
  end
  local session_id, generation = state.session and state.session.id, client.host_get_generation()
  if not session_id then refused() return end
  rpc.session.exchange_list(session_id, {}, function(interaction_list, request_error)
    if harness_state() ~= state or not state.session or state.session.id ~= session_id
      or client.host_get_generation() ~= generation then return end
    if request_error then
      report_undo_failure(request_error)
      refused()
      return
    end
    local exchange_picker = require("forge.views.harness.exchange_picker")
    local current_exchange_list = exchange_picker.current(interaction_list)
    local option_list = {}
    if recovery and not recovery.pending then
      option_list[#option_list + 1] = { id = "undo-file-restore", label = "Undo last file restore",
        columns = { "", "", "Undo last file restore" }, value = { undo_file_restore = true } }
    end
    local first_exchange = current_exchange_list[1]
    if first_exchange then
      local unavailable = first_exchange.rollback_unavailable
      option_list[#option_list + 1] = {
        id = "before-first-exchange",
        label = "Before first exchange" .. (unavailable and " · unavailable" or ""),
        columns = { "", "", unavailable and ("Before first exchange · " .. unavailable) or "Before first exchange" },
        value = { first_removed = first_exchange },
      }
    end
    exchange_picker.append(option_list, current_exchange_list, function(interaction, first_removed)
      return {
        suffix = not first_removed and " · latest" or nil,
        unavailable = first_removed and first_removed.rollback_unavailable,
        disabled_reason = not first_removed and "There are no later exchanges to roll back" or nil,
        value = { id = interaction.id, retained_ordinal = interaction.ordinal, first_removed = first_removed },
      }
    end)
    open_exchange_picker(
      state,
      "Undo",
      option_list,
      #option_list,
      "This session has no exchanges available to undo.",
      function(destination)
        if harness_state() ~= state or not state.session or state.session.id ~= session_id
          or client.host_get_generation() ~= generation then return end
        if destination.undo_file_restore then
          rpc.active.exchange_recovery(session_id, { action = "undo" }, function(preview, err)
            if harness_state() ~= state or not state.session or state.session.id ~= session_id
              or client.host_get_generation() ~= generation then return end
            if err then report_undo_failure(err, "Harness recovery") return end
            confirm_restore_preview(preview)
          end)
        elseif destination.first_removed then
          local removed = destination.first_removed
          if removed.rollback_unavailable then
            report_undo_failure(removed.rollback_unavailable)
          else
            local latest = interaction_list[#interaction_list]
            confirm_rollback(removed, latest.id, destination.retained_ordinal)
          end
        end
      end
    )
  end)
end

---Open interaction history directly unless an unfinished file restore needs recovery.
---
---`refused`, from `composer_draft.take` when `/undo` was submitted, returns the command to the
---composer when no picker opens, so a refusal never consumes what the user typed.
---@param refused? fun()
function M.open_undo_picker(refused)
  refused = refused or function() end
  local state = harness_state()
  if state.restore_applying then
    notifications.warn("A rollback is already in progress", "Harness undo")
    refused()
    return
  end
  if not state.session then refused() return end
  local session_id, generation = state.session.id, client.host_get_generation()
  rpc.active.exchange_recovery(session_id, {}, function(recovery, err)
    if harness_state() ~= state or not state.session or state.session.id ~= session_id
      or client.host_get_generation() ~= generation then return end
    if err then report_undo_failure(err, "Harness recovery") refused() return end
    if not recovery or recovery == vim.NIL then open_exchange_undo_picker(nil, refused) return end
    if recovery.applying then
      notifications.warn("A rollback is already in progress", "Harness undo")
      refused()
      return
    end
    if not recovery.pending then open_exchange_undo_picker(recovery, refused) return end
    local choices = { { label = "Cancel", value = "cancel" } }
    choices[#choices + 1] = { label = "Continue interrupted restore", value = "continue" }
    choices[#choices + 1] = { label = "Restore pre-restore files", value = "undo" }
    open_choice_picker(state, "Harness restore", "An interrupted restore requires recovery.", choices, function(choice)
      if harness_state() ~= state or not state.session or state.session.id ~= session_id
        or client.host_get_generation() ~= generation then return end
      if choice ~= "undo" and choice ~= "continue" then return end
      if harness_state() ~= state or not state.session or state.session.id ~= session_id then return end
      rpc.active.exchange_recovery(session_id, { action = choice }, function(result, failure)
        if harness_state() ~= state or not state.session or state.session.id ~= session_id
          or client.host_get_generation() ~= generation then return end
        if failure then report_undo_failure(failure, "Harness recovery") synchronize_state() return end
        if choice == "undo" then confirm_restore_preview(result) else synchronize_state() end
      end)
    end)
  end)
end

local function select_agent_timeline(state, target_run_id, navigation, exchange_id)
  local previous_run_id, previous_exchange_id = state.selected_agent_run_id, state.selected_agent_exchange_id
  state.selected_agent_run_id = target_run_id
  state.selected_agent_exchange_id = exchange_id
  M.attach_prompt(state)
  -- Keep the composer eligibility aligned with the transcript after a failed selection.
  local function selection_settled(outcome, detail)
    local failure = type(outcome) == "string" and outcome or (outcome == false and (detail or true)) or nil
    if not failure or state.selected_agent_run_id ~= target_run_id
      or state.selected_agent_exchange_id ~= exchange_id then return end
    state.selected_agent_run_id = previous_run_id
    state.selected_agent_exchange_id = previous_exchange_id
    M.attach_prompt(state)
    M.render(state)
  end
  if state.presentation then
    local immediate = state.presentation.select_agent(target_run_id, selection_settled, navigation, exchange_id)
    if type(immediate) == "string" then selection_settled(immediate) end
  end
  M.render(state)
end

---Inspect one child timeline or return to Main.
---@param selector string
---@param navigation? HarnessTimelineNavigation
function M.select_agent(selector, navigation, target_state)
  local state = target_state or harness_state()
  local run_id
  if selector:lower() ~= "main" then
    local run, resolve_error = require("forge.views.harness.agent_catalog").resolve(state, selector)
    if not run then
      notifications.warn(resolve_error or ("No child agent matches " .. selector), "Harness agent")
      return
    end
    run_id = run.id
    if run.parent_exchange then
      select_agent_timeline(state, run_id, navigation, run.parent_exchange)
      return
    end
  end
  select_agent_timeline(state, run_id, navigation)
end

---Follow a saved child assignment to the exact exchange it records.
---@param session_id string
---@param exchange_id string
function M.select_agent_exchange(session_id, exchange_id)
  select_agent_timeline(harness_state(), session_id, "follow", exchange_id)
end

function M.open_agent_picker(target_state)
  local state = target_state or harness_state()
  require("forge.views.harness.agent_picker").open({
    host = picker_host(state),
    state_provider = function() return state end,
    on_select = function(run_id, run)
      if run then select_agent_timeline(state, run_id, nil, run.parent_exchange)
      else M.select_agent(run_id or "main", nil, state) end
    end,
  })
end

function M.open_session_picker(target_state)
  require("forge.views.harness.session_picker").open(picker_host(target_state or harness_state()), { manage_sessions = true })
end

function M.open_last_session()
  require("forge.views.harness.session_picker").open_last()
end

function M.open_info_picker(target_state)
  local state = target_state or harness_state()
  local session_id = state.session and state.session.id
  if type(session_id) ~= "string" or session_id == "" then
    M.report_uninitialized(state, "Harness session info")
    return
  end
  local copied = false
  local function spec()
    return {
      owner = "harness-info",
      host = picker_host(state),
      page_list = { {
        id = "session-info",
        title = "Session Info",
        column_headers = { "Property", "Value", "" },
        option_list = { {
          id = "session-id",
          label = "Session ID",
          detail = session_id,
          columns = { "Session ID", session_id, copied and "copied!" or "l copy" },
        } },
        read_only = true,
      } },
      action_list = { {
        key = control_keys.copy_id,
        label = copied and "copied!" or "copy",
        desc = "Copy session ID",
        callback = function(_, active_picker)
          vim.fn.setreg('"', session_id, "v")
          vim.fn.setreg("+", session_id, "v")
          copied = true
          active_picker.update(spec())
        end,
      } },
      on_confirm = function() return false end,
    }
  end
  picker.open(spec())
end

function M.open_config(editor)
  local state = editor and editor.target.session or harness_state()
  local window = vim.api.nvim_get_current_win()
  local current_buffer = vim.api.nvim_win_get_buf(window)
  if not state.session or (not editor and current_buffer ~= state.transcript_buf and current_buffer ~= state.composer_buf) then
    require("forge.views.harness.global_settings").open({ window_list = { window }, control_win = window })
    return
  end
  local host = editor and { window_list = { window }, control_win = window } or picker_host(state)
  require("forge.views.harness.settings").open(state, host)
end

--- Open the permission controls for the currently addressed conversation.
---@param editor? table
function M.open_permissions(editor)
  local state = editor and editor.target.session or harness_state()
  if not state.session then M.report_uninitialized(state, "Harness permissions") return end
  local session_id, epoch, generation = state.session.id, state.runtime_epoch, client.host_get_generation()
  local owns_prompt = editor and require("forge.shared.prompt").capture_owner(editor)
  local function current()
    local owns_editor = owns_prompt and owns_prompt() or not editor and harness_state() == state
    return owns_editor and state.session and state.session.id == session_id
      and state.runtime_epoch == epoch and client.host_get_generation() == generation
  end
  local window = vim.api.nvim_get_current_win()
  local host = editor and { window_list = { window }, control_win = window } or picker_host(state)
  require("forge.views.harness.permissions").open({
    state = state, host = host, current = current,
    refresh = function(completed) synchronize_state(completed, state) end,
    permission = function(change, completed)
      M.task_transition({ action = "permission", change = change }, nil, completed, rpc.active.permission_set, state)
    end,
    check_editing = function(enabled, completed) M.set_check_editing(state, enabled, completed) end,
    tui_test = function(completed) M.toggle_tui_test(state, completed) end,
    sandbox_override = function(value, completed)
      M.configure({ sandbox_override = value == nil and vim.empty_dict() or { value = value } }, completed, state)
    end,
    config = function() M.open_config(editor) end,
  })
end

---List provider-owned background shells and terminate only the selected shell.
function M.open_background_picker()
  local state = harness_state()
  if state.capability and state.capability.background_terminals == false then
    notifications.warn("The current provider does not support background terminals", "ForgeHarness")
    return
  end
  if not state.capability or state.capability.background_terminals ~= true then
    notifications.warn("Background terminal capability is not available yet", "ForgeHarness")
    return
  end
  local session_id, generation = state.session.id, client.host_get_generation()
  local function current()
    return state.session and state.session.id == session_id and client.host_get_generation() == generation
  end
  rpc.active.document(session_id, { operation = "background_terminals" }, function(inventory, failure)
    if not current() then return end
    if failure then notifications.error(failure, "Select Background Terminal") return end
    -- The picker lists this live read, so the status count adopts it rather than a stale push.
    if state.presentation and state.presentation.terminals then state.presentation.terminals.adopt(inventory) end
    if not inventory.supported then
      notifications.warn("The current provider does not support background terminals", "ForgeHarness")
      return
    end
    local options = {}
    for _, terminal in ipairs(inventory.terminal or {}) do
      options[#options + 1] = { label = require("forge.render.harness.command").display(terminal.command):gsub("%s+", " "), detail = "Terminal " .. terminal.id, value = terminal.id }
    end
    open_choice_picker(state, "Terminate Background Terminal", nil, options, function(id)
      if not current() then return end
      rpc.active.document(session_id, { operation = "terminate_terminal", id = id }, function(_, terminate_failure)
        if not current() then return end
        if terminate_failure then notifications.error(terminate_failure, "Select Background Terminal") end
        if state.presentation and state.presentation.terminals then state.presentation.terminals.refresh() end
      end)
    end, { empty_text = "No background terminals are running." })
  end)
end

---Explain how an edit ended when its message left the queue before the edit took hold.
---@param recovered ("sent"|"edited")?
---@param saved_draft? ForgePromptDraft
function M.report_recovered_edit(recovered, saved_draft)
  if recovered == "sent" then
    notifications.info("The queued message was sent before the edit took hold. The composer shows your earlier draft again.", "ForgeHarness")
  elseif recovered == "edited" then
    local message = "The queued message was sent before the edit took hold. Your changed text is now a normal draft."
    if saved_draft then message = message .. " Press Up to recall your earlier draft." end
    notifications.warn(message, "ForgeHarness")
  end
end

local function finish_queue_edit(state, text, unqueue)
  local edit = state.queue_edit
  local selected = attachment.capture(state.composer_buf)
  local selected_placement = attachment.placement_for_text(selected, text)
  local previous = edit.entry
  local original, failure, attachments, recovered, placement = queue_editor.finish(state, text, unqueue, model_command)
  if failure then
    if edit.entry ~= previous then
      local entry = edit.entry
      set_composer_text(state.composer_buf, edit.drafts[entry], edit.attachments[entry],
        edit.placement and edit.placement[entry])
      M.refresh_winbar()
    end
    notifications.warn(failure, "ForgeHarness")
    return
  end
  local saved_draft
  if recovered == "edited" and (edit.original_draft:find("%S") or #(edit.original_attachments or {}) > 0) then
    saved_draft = { text = edit.original_draft, attachments = edit.original_attachments, placement = edit.original_placement }
    prompt_history.record(saved_draft)
  elseif unqueue and not recovered then
    -- The composer takes the unqueued message, so the draft it held before editing moves into prompt
    -- history, where Up recalls it.
    if original and (original:find("%S") or #(attachments or {}) > 0) then
      saved_draft = { text = original, attachments = attachments or {}, placement = placement }
      prompt_history.record(saved_draft)
    end
    original, attachments, placement = text, selected.attachments, selected_placement
  elseif text ~= "" and not recovered then prompt_history.record(text) end
  set_composer_text(state.composer_buf, original, attachments, placement)
  if state.composer_win and vim.api.nvim_win_is_valid(state.composer_win) then
    layout.resize_composer(state.composer_buf, state.composer_win)
    if unqueue then vim.api.nvim_set_current_win(state.composer_win) end
  end
  M.refresh_winbar()
  M.report_recovered_edit(recovered, saved_draft)
  if saved_draft and not recovered then
    notifications.info("Your earlier draft was saved to prompt history; press Up to recall it.", "ForgeHarness")
  end
  if state.presentation and not recovered then state.presentation.follow_tail() end
end

---Recover an edit after delivery won its reservation, keeping edits on other messages.
---@param state table
function M.settle_delivered_edit(state)
  if queue_editor.delivered(state) then finish_queue_edit(state, composer_text(state.composer_buf), false) end
end

---Explain why no session is attached: a recorded startup failure, or startup still running.
---@param state table
---@param title string
function M.report_uninitialized(state, title)
  if state.start_failure then
    notifications.error("Harness failed to start: " .. state.start_failure .. ". Reopen Harness to retry.", title)
  else
    notifications.warn("Harness is still initializing", title)
  end
end

---Keep unowned startup drafts out of session history and the input pipeline.
---@param state ForgeHarnessPresentationState
---@param command? string
---@return boolean
local function admit_composer_input(state, command)
  if state.switching_provider then
    -- The destination session is still opening.
    notifications.warn((state.switch_notice or "Switching the Harness provider")
      .. ". The draft stays in the composer; submit it again once the switch finishes.", "ForgeHarness")
    return false
  end
  local host_error = state.host_error
  -- /debug needs the saved session ID and the original error, even after a host exit.
  if host_error and command ~= "/debug" then
    -- Reopen the saved session on submit. The draft stays in the composer for the next submit.
    if not require("forge.views.harness").reconnect(state, true) then
      notifications.error(state.execution_notice or host_error, "ForgeHarness")
    end
    return false
  end
  if not state.session or type(state.session.id) ~= "string" or state.session.id == "" then
    M.report_uninitialized(state, "ForgeHarness")
    return false
  end
  return true
end

---Preserve drafts when the owner cannot execute them, while leaving navigation available.
---@param state ForgeHarnessPresentationState
---@return boolean
local function admit_execution(state)
  local unavailable = state.startup_failure or activity.unavailable_reason(state)
  if not unavailable then return true end
  notifications.error("Session unavailable: " .. unavailable, "ForgeHarness")
  return false
end

local function leave_composer_insert(state)
  if vim.api.nvim_get_current_win() == state.composer_win then vim.cmd.stopinsert() end
end

local function handle_activation_command(state, command)
  if command == "/activate" then
    local session_id = state.session and state.session.id
    if type(session_id) ~= "string" or session_id == "" or state.initial_snapshot_pending then
      M.report_uninitialized(state, "ForgeHarness")
      return
    end
    leave_composer_insert(state)
    M.activate_for_editor(state)
  else
    leave_composer_insert(state)
    session.deactivate_session()
  end
  require("forge.text").invalidate(state.composer_buf)
  set_composer_text(state.composer_buf, "")
end

---@param state ForgeHarnessPresentationState
---@param parsed ForgeHarnessSlashCommand
local function dispatch_slash_command(state, parsed)
  local text = assert(parsed.label)
  if text == "/detach" then
    local composer = state.composer_buf
    local paths = attachment.capture(composer).attachments
    set_composer_text(composer, "", paths)
    local options = {}
    for index, path in ipairs(paths) do
      options[#options + 1] = { label = attachment.filename(path), detail = path, value = index }
    end
    open_choice_picker(state, "Remove attachment", nil, options, function(index)
      if state.composer_buf ~= composer or not vim.api.nvim_buf_is_valid(composer)
        or not vim.deep_equal(paths, attachment.capture(composer).attachments) then return end
      table.remove(paths, index)
      attachment.restore(composer, paths)
    end, { empty_text = "No attached files" })
    return
  end
  if text == "/capabilities" then
    set_composer_text(state.composer_buf, "")
    require("forge.views.harness.capability_picker").open(picker_host(state), state)
    return
  end
  if text == "/info" then
    set_composer_text(state.composer_buf, "")
    M.open_info_picker()
    return
  end
  if text == "/usage" then
    set_composer_text(state.composer_buf, "")
    provider_usage.open(state, picker_host(state))
    return
  end
  if text == "/health" then
    set_composer_text(state.composer_buf, "")
    require("forge.views.harness.health_picker").open(picker_host(state), state.session.id)
    return
  end
  if text == "/context" then
    set_composer_text(state.composer_buf, "")
    require("forge.views.harness.context").open(state, picker_host(state))
    return
  end
  if text == "/artifacts" then
    set_composer_text(state.composer_buf, "")
    browse_artifacts(state)
    return
  end
  if text == "/queue clear" then
    set_composer_text(state.composer_buf, "")
    input_state.clear_queue(state)
    return
  end
  if text == "/task" or text == "/plan" then
    set_composer_text(state.composer_buf, "")
    if text == "/task" then task_control.open(state, picker_host(state), M.task_transition)
    else task_control.plans(state, picker_host(state), false, M.task_transition) end
    return
  end
  if text == "/task new" then
    set_composer_text(state.composer_buf, "")
    task_control.new(picker_host(state), function(kind)
      if kind == "implement" then task_control.plans(state, picker_host(state), true, M.task_transition)
      else restore_composer_prompt("/" .. kind .. " ") end
    end)
    return
  end
  if parsed.task then
    prompt_history.record(parsed.text)
    M.task_transition(parsed.task, parsed.text)
    return
  end
  if text == "/recap" then
    set_composer_text(state.composer_buf, "")
    recap.request(state, function()
      render_status_hint(state)
    end)
    return
  end
  if text == "/bg" then
    set_composer_text(state.composer_buf, "")
    M.open_background_picker()
    return
  end
  prompt_history.record(parsed.text)
  if parsed.permission then
    set_composer_text(state.composer_buf, "")
    M.task_transition({ action = "permission", change = parsed.permission }, nil, nil, rpc.active.permission_set)
    return
  end
  if text == "/tui" then
    set_composer_text(state.composer_buf, "")
    M.toggle_tui_test(state)
    return
  end
  if text == "/effort" then
    set_composer_text(state.composer_buf, "")
    M.select_effort()
    return
  end
  if text == "/model" then
    set_composer_text(state.composer_buf, "")
    M.select_model()
    return
  end
  if text == "/provider" then
    set_composer_text(state.composer_buf, "")
    M.select_provider()
    return
  end
  if text == "/checks" then
    set_composer_text(state.composer_buf, "")
    require("forge.views.harness.checks").open(state, picker_host(state))
    return
  end
  local check_editing = text:match("^/checks%s+edit%s+(%S+)$")
  if check_editing == "on" or check_editing == "off" then
    set_composer_text(state.composer_buf, "")
    M.set_check_editing(state, check_editing == "on")
    return
  end
  if text == "/skills" then
    set_composer_text(state.composer_buf, "")
    M.open_skill_picker()
    return
  end
  if text == "/instructions" then
    set_composer_text(state.composer_buf, "")
    M.open_instruction_picker()
    return
  end
  if text == "/mcp" then
    set_composer_text(state.composer_buf, "")
    M.open_mcp_picker()
    return
  end
  if text == "/fork" then
    M.fork_session(nil, { restore_draft = take_session_command(state) })
    return
  end
  if text == "/fork-at" then
    M.open_fork_at_picker(take_session_command(state))
    return
  end
  if text == "/clear" then
    set_composer_text(state.composer_buf, "")
    require("forge.views.harness").new_session(nil, { open_mode = "current" })
    return
  end
  if text == "/questions" then
    set_composer_text(state.composer_buf, "")
    M.reopen_question()
    return
  end
  if text == "/agents edit" then
    set_composer_text(state.composer_buf, "")
    require("forge.views.harness.subagent_profiles").open(state, picker_host(state), parsed.profile)
    return
  end
  if text == "/agents" then
    set_composer_text(state.composer_buf, "")
    M.open_agent_picker()
    return
  end
  if text == "/sessions" or text == "/s" then
    set_composer_text(state.composer_buf, "")
    M.open_session_picker()
    return
  end
  if text == "/last" then
    set_composer_text(state.composer_buf, "")
    M.open_last_session()
    return
  end
  if text == "/undo" then
    local composer = state.composer_buf
    local refused = require("forge.views.harness.composer_draft").take(composer,
      vim.api.nvim_buf_get_lines(composer, 0, -1, false), {},
      function() return harness_state() == state and state.composer_buf == composer end)
    M.open_undo_picker(function() refused() end)
    return
  end
  if parsed.name == "/agents" then
    set_composer_text(state.composer_buf, "")
    M.select_agent(parsed.profile)
    return
  end
  if parsed.name == "/autocompact" then
    local policy = vim.deepcopy(state.session.auto_compaction or { threshold_tokens = 128000 })
    policy.enabled = parsed.argument ~= "clear"
    if parsed.threshold then policy.threshold_tokens = parsed.threshold end
    set_composer_text(state.composer_buf, "")
    M.configure({ auto_compaction = policy })
    return
  end
  if text == "/compact" then
    set_composer_text(state.composer_buf, "")
    M.compact()
    return
  end
  if parsed.name == "/rename" or parsed.name == "/r" then
    set_composer_text(state.composer_buf, "")
    M.rename_session(parsed.argument)
    return
  end
  if parsed.name == "/fork" then
    M.fork_session(parsed.argument, { restore_draft = take_session_command(state) })
    return
  end
  if parsed.name == "/worktree" then
    if state.selected_agent_run_id then
      notifications.warn("Run /worktree in the main conversation.", "ForgeHarness")
      return
    end
    local draft = attachment.capture(state.composer_buf)
    draft.placement = attachment.placement_for_text(draft, parsed.argument)
    draft.text = parsed.argument
    require("forge.views.harness.worktree").start(state, draft, take_session_command)
    return
  end
  if parsed.name == "/btw" then
    local draft = attachment.capture(state.composer_buf)
    draft.text = parsed.argument
    M.fork_session(nil, { aside_prompt = draft, restore_draft = take_session_command(state) })
    return
  end
  if parsed.name == "/new" then
    set_composer_text(state.composer_buf, "")
    require("forge.views.harness").new_session(parsed.argument, { open_mode = "tab" })
    return
  end
  if parsed.name == "/effort" then
    set_composer_text(state.composer_buf, "")
    M.configure({ effort = parsed.argument })
    return
  end
  if text == "/fast" or text == "/ultrafast" then
    set_composer_text(state.composer_buf, "")
    M.toggle_service_tier(text:sub(2))
    return
  end
  if text == "/permissions" then
    set_composer_text(state.composer_buf, "")
    M.open_permissions()
    return
  end
  if text == "/config" or parsed.name == "/log" then
    set_composer_text(state.composer_buf, "")
    local settings = require("forge.views.harness.settings")
    if text == "/config" then M.open_config()
    else settings.log(state.session.id, parsed.argument) end
    return
  end
  error("Unhandled Harness slash command: " .. text)
end

local function submit_to_queue(state, draft, text, config, prompt, compact)
  local attachments = draft.attachments
  if not state.prompt_recall then prompt_history.record(draft.text) end
  local authored = state.prompt_recall and prompt and prompt ~= text and { text = draft.text, attachments = attachments } or nil
  local restore = require("forge.views.harness.composer_draft").take(state.composer_buf,
    vim.split(draft.text, "\n", { plain = true }), attachments, function() return not state.queue_edit end, draft.placement)
  if compact then input_state.queue_compaction(state, restore)
  else
    input_state.submit(state, prompt or text, attachments, "queue", config, nil, restore, nil, authored,
      attachment.placement_for_text(draft, prompt or text))
  end
  M.refresh_winbar()
end

---Resolve typed model syntax before consuming the draft or leaving Insert mode.
---@param state ForgeHarnessPresentationState
---@param draft ForgePromptDraft
---@param argument string
---@param queued boolean
local function submit_model(state, draft, argument, queued)
  local composer, session_id = state.composer_buf, state.session.id
  local generation, epoch = client.host_get_generation(), state.runtime_epoch
  local revision = vim.api.nvim_buf_get_changedtick(composer)
  local fence = state.input and state.input.submission_fence or input_state.control_fence(state)
  require("forge.views.harness.provider_catalog").models(false, function(models, catalog_failure)
    if harness_state() ~= state or state.composer_buf ~= composer or not state.session
      or state.session.id ~= session_id or state.runtime_epoch ~= epoch or client.host_get_generation() ~= generation
      or not vim.api.nvim_buf_is_valid(composer) or vim.api.nvim_buf_get_changedtick(composer) ~= revision
      or state.queue_edit then return end
    if catalog_failure then
      report_configuration_error("the model catalog is unavailable: " .. catalog_failure)
      return
    end
    local config, prompt, failure = require("forge.views.harness.model_options").resolve_command(models or {}, argument, true)
    if not config then report_configuration_error(assert(failure)) return end
    if config.effort and not state.capability.effort_selection then
      notifications.warn("The current provider does not support reasoning effort selection", "ForgeHarness")
      return
    end
    local body = prompt or ""
    if body ~= "" and slash_command.parse(body).name then
      notifications.warn("Use a prompt after the model configuration.", "ForgeHarness")
      return
    end
    if queued or body ~= "" then
      if not admit_execution(state) then return end
      leave_composer_insert(state)
      input_state.under_fence(state, fence, function()
        submit_to_queue(state, draft, vim.trim(draft.text), config, body)
      end)
      return
    end
    leave_composer_insert(state)
    prompt_history.record(draft.text)
    set_composer_text(composer, "")
    local selected = selected_settings(state)
    if config.model == selected.model and (config.effort == nil or config.effort == selected.effort) then
      notifications.info(("The session already uses %s%s; nothing changed."):format(config.model,
        config.effort and (" with " .. config.effort .. " effort") or ""), "ForgeHarness")
      return
    end
    M.configure(config)
  end)
end

---@param intent 'submit'|'queue'|'steer'
local function submit_composer(intent)
  local state = harness_state()
  local composer = state.composer_buf
  dismiss_composer_completion(composer)
  local draft = attachment.capture(composer)
  local text = vim.trim(draft.text)

  if state.queue_edit then
    if not admit_composer_input(state) or not attachments_ready(composer) then return end
    require("forge.text").invalidate(composer)
    state.execution_notice = nil
    finish_queue_edit(state, draft.text, intent == "queue")
    return
  end
  if text == "" and #draft.attachments == 0 then return end

  local parsed = slash_command.parse(draft.text)
  if parsed.kind == "invalid" and draft.placement then
    -- Attached labels are prompt content, but fixed commands such as /detach take no arguments.
    local spelling = draft.text
    for index = #draft.placement, 1, -1 do
      local point = draft.placement[index]
      spelling = spelling:sub(1, point.offset) .. spelling:sub(point.offset + #point.label + 1)
    end
    local command = slash_command.parse(spelling)
    if command.kind == "command" then parsed = command end
  end
  local command = parsed.name
  local activation = command == "/activate" or command == "/deactivate"
  if not activation and not admit_composer_input(state, command) then return end
  if parsed.kind == "invalid" then notifications.warn(assert(parsed.failure), "ForgeHarness") return end
  if intent == "queue" and command and not parsed.queues then intent = "submit" end
  if intent == "steer" and command and not parsed.steers then
    notifications.warn("Use Submit to run " .. command .. " as a Harness command.", "ForgeHarness")
    return
  end
  if not attachments_ready(composer) then return end
  if activation then
    handle_activation_command(state, command)
    return
  end
  if intent ~= "steer" then require("forge.text").invalidate(composer) end
  if command == "/debug" then
    local prompt = require("forge.views.harness.debug_prompt").build(state, parsed.argument or "")
    leave_composer_insert(state)
    require("forge.views.harness").new_session(nil, {
      open_mode = "tab", initial_prompt = { text = prompt, attachments = draft.attachments },
      restore_draft = take_session_command(state),
    })
    return
  end
  state.execution_notice = nil

  -- Explicit queue input always targets Main, even while inspecting a child.
  if state.selected_agent_run_id and not command and intent ~= "queue" then
    notifications.warn("Child timelines are read-only. Return to Main to send a prompt.", "Agents")
    return
  end
  if parsed.report then
    if state.selected_agent_run_id then
      notifications.warn("Run /report in the main Harness conversation.", "ForgeHarness")
      return
    end
    if not admit_execution(state) then return end
    local prompt = require("forge.views.harness.report_prompt").build(parsed.report)
    if intent == "queue" then
      submit_to_queue(state, draft, text, nil, prompt)
    else
      leave_composer_insert(state)
      if not state.prompt_recall then prompt_history.record(text) end
      begin_request(text, true, nil, nil, nil, prompt)
    end
    return
  end
  if not command then
    -- Only a turn that is waiting on its questions takes the message as their answer; an optional
    -- question left over from finished work keeps its picker, and the message starts new work.
    if intent ~= "queue" and not state.selected_agent_run_id
      and state.status and state.status.kind == "awaiting_input"
      and require("forge.views.harness.questions").count(state) > 0 then
      M.answer_questions_from_composer(state, draft, text)
      return
    end
    if not admit_execution(state) then return end
    if intent == "queue" then submit_to_queue(state, draft, text) return end
    if intent == "submit" then leave_composer_insert(state) end
    if not state.prompt_recall then prompt_history.record(text) end
    begin_request(text, true, intent == "steer" and draft.attachments or nil)
    return
  end

  local capability = state.capability or {}
  if command == "/compact" or parsed.threshold then
    if not capability.native_compact then
      notifications.warn(command == "/compact" and "The current provider does not support manual context compaction"
        or "The current provider does not support automatic context compaction.", "ForgeHarness")
      return
    end
  elseif command == "/model" and parsed.argument ~= "" and not capability.model_selection then
    notifications.warn("The current provider does not support model selection", "ForgeHarness")
    return
  elseif command == "/effort" and parsed.argument ~= "" and not capability.effort_selection then
    notifications.warn("The current provider does not support reasoning effort selection", "ForgeHarness")
    return
  end

  if command == "/model" and parsed.argument ~= "" then
    submit_model(state, draft, assert(parsed.argument), intent == "queue")
    return
  end
  local queued = intent == "queue" and parsed.queues
  if command == "/compact" and not admit_execution(state) then return end
  leave_composer_insert(state)
  if queued then submit_to_queue(state, draft, text, nil, nil, true)
  else dispatch_slash_command(state, parsed) end
end

---Send a composer message as the answer to the questions the running turn waits on.
---
---The model waits inside its question tool, so a steer or prompt would stay unread until the
---question is answered; the message answers it instead, and the model reads it at once. The
---composer empties at once and gets the draft back if the host refuses the answer.
---@param state ForgeHarnessPresentationState
---@param draft table captured composer draft
---@param text string trimmed message text
function M.answer_questions_from_composer(state, draft, text)
  local composer = state.composer_buf
  local restore = require("forge.views.harness.composer_draft").take(composer,
    vim.split(draft.text, "\n", { plain = true }), draft.attachments, function()
      return harness_state() == state and state.composer_buf == composer
    end, draft.placement)
  leave_composer_insert(state)
  prompt_history.record(text)
  require("forge.views.harness.questions").answer_pending_from_composer(state, text, draft.attachments or {}, function(failure)
    if failure then restore() end
    if harness_state() == state then M.render() end
  end)
end

function M.submit() submit_composer("submit") end

---Send an opening message to the new session without interpreting composer commands.
---@param state ForgeHarnessPresentationState
---@param prompt string|ForgePromptDraft
---@param completed? fun(failure?:string)
---@return boolean transferred Whether the new composer took ownership of the prompt.
function M.submit_initial_prompt(state, prompt, completed)
  local composer = state.composer_buf
  if not (composer and vim.api.nvim_buf_is_valid(composer)) then return false end
  local draft = attachment.capture(composer)
  if vim.trim(draft.text) ~= "" or #draft.attachments > 0 or attachment.pending(composer) then
    notifications.warn("The initial prompt was not sent because the new composer already has a draft.", "ForgeHarness")
    return false
  end
  if type(prompt) == "string" then prompt = { text = prompt, attachments = {} } end
  set_composer_text(composer, prompt.text, prompt.attachments, prompt.placement)
  if not admit_composer_input(state) or not admit_execution(state) then
    if completed then completed("The resumed session cannot accept a prompt") end
    return true
  end
  leave_composer_insert(state)
  prompt_history.record(prompt.text, state)
  begin_request(prompt.text, true, nil, nil, nil, nil, completed, state)
  return true
end

---Send the composer into the active provider turn without creating a new interaction.
function M.steer_submit() submit_composer("steer") end

---Queue a follow-up in Main independently of active waits.
function M.queue_submit() submit_composer("queue") end

function M.edit_queued(direction)
  local state = harness_state()
  if not attachments_ready(state.composer_buf) then return end
  if queue_editor.delivered(state) then M.settle_delivered_edit(state) return end
  local draft = composer_text(state.composer_buf)
  local text, failure, attachments, recovered, placement = queue_editor.move(state, draft, direction)
  if failure then notifications.warn(failure, "ForgeHarness") return end
  if not text then return end
  vim.cmd.stopinsert()
  set_composer_text(state.composer_buf, text, attachments, placement)
  if state.composer_win and vim.api.nvim_win_is_valid(state.composer_win) then
    layout.resize_composer(state.composer_buf, state.composer_win)
    vim.api.nvim_set_current_win(state.composer_win)
  end
  M.refresh_winbar()
  M.report_recovered_edit(recovered)
  if state.presentation then state.presentation.follow_tail() end
end

---@param delta integer
function M.jump_prompt(delta)
  local state = harness_state()
  if vim.api.nvim_get_current_buf() ~= state.transcript_buf then
    if not (state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win)) then return end
    vim.api.nvim_set_current_win(state.transcript_win)
  end
  if state.presentation then state.presentation.navigate_prompt(delta < 0) end
end

function M.toggle_activity()
  local state = harness_state()
  if vim.api.nvim_get_current_buf() ~= state.transcript_buf then
    if not (state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win)) then return end
    vim.api.nvim_set_current_win(state.transcript_win)
  end
  if state.presentation and state.presentation.toggle_heading(vim.api.nvim_get_current_win()) then return end
end

---Step through the target session's thinking levels or provider jumplist without changing focus.
---@param direction integer
---@param state? ForgeHarnessPresentationState Defaults to the current Harness presentation.
function M.change_effort(direction, state)
  state = state or harness_state()
  if not state.session or not state.session.provider or state.switching_provider then return end
  if state.host_error then notifications.error(state.host_error, "Harness effort") return end
  local session_id, provider = state.session.id, state.session.provider
  local generation, runtime_epoch = client.host_get_generation(), state.runtime_epoch
  local options = require("forge.views.harness.model_options")
  local jumplist = require("forge.views.harness.model_jumplist")
  local function current_session()
    return state.session and state.session.id == session_id and state.session.provider == provider
      and client.host_get_generation() == generation and state.runtime_epoch == runtime_epoch
      and not state.switching_provider and not state.host_error
  end
  local function step(model_list, entries)
    if not current_session() then return end
    local destination, source = jumplist.step(model_list, entries, selected_settings(state), direction,
      state.capability or {})
    if not destination or not source then return end
    local previous = state.effort_preview
    if previous and (previous.session_id ~= session_id or previous.provider ~= provider
        or previous.generation ~= generation or previous.runtime_epoch ~= runtime_epoch) then previous = nil end
    local base = previous and previous.base or source
    local base_tier = base.service_tier
    local effort, tier = destination.effort, destination.service_tier
    local change = jumplist.change(base, destination)
    local preview = { change = change, base = base,
      session_id = session_id, provider = provider, generation = generation, runtime_epoch = runtime_epoch }
    state.effort_preview = (change.model or effort ~= base.effort or tier ~= base_tier or change.context_window) and preview or nil
    M.refresh_winbar(state)
    if not state.effort_preview then return end
    vim.defer_fn(function()
      if state.effort_preview ~= preview then return end
      state.effort_preview = nil
      if not current_session() then return end
      local setting = selected_settings(state)
      local source = options.find(model_list, setting.model)
      if not source or source.id ~= base.model or options.thinking(source, setting.effort) ~= base.effort
        or setting.service_tier ~= base_tier or options.context_id(source, setting.context_window) ~= base.context_window then
        M.refresh_winbar(state)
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
  local state = not editor and harness_state() or editor.target.session
  if not editor and state.capability.effort_selection ~= true then
    state.configuration_error = "The current provider does not support reasoning effort selection"
    M.refresh_winbar()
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
    picker.open({ owner = loading_owner, host = picker_host(state), page_list = { {
      id = "effort-loading", title = "Select Reasoning Effort", option_list = {}, empty_text = "Loading reasoning options...",
    } }, on_confirm = function() return false end })
  end
  local current = editor and shared_prompt.capture_owner(editor)
    or function() return harness_state() == state and state.session and state.session.id == session_id end
  local function show(model_list, failure)
    if not current() then return end
    if failure then
      if loading and picker.is_open(loading_owner) then picker.close() end
      notifications.error(failure, "Harness effort")
      return
    end
    if loading and not picker.is_open(loading_owner) then return end
    local selection = editor and shared_prompt.selection(editor) or M.prompt_selection(state)
    local model_options = require("forge.views.harness.model_options")
    local model = model_options.find(model_list, selection.model)
    local choice = model_options.reasoning_choices(model)
    local current_effort = model_options.thinking(model, selection.effort)
    local options = vim.tbl_map(function(effort)
      return { label = effort, detail = detail_list[effort] or "Provider-advertised reasoning choice", value = effort }
    end, choice)
    local function open(host)
      open_choice_picker(state, "Select Reasoning Effort", nil, options, function(effort)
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
  local state = harness_state()
  if (tier == "fast" and state.capability.fast_mode ~= true)
    or (tier == "ultrafast" and state.capability.ultrafast_mode ~= true)
  then
    state.configuration_error = "The current provider does not support " .. tier .. " mode"
    M.refresh_winbar()
    return
  end
  if tier == "default" then M.configure({ service_tier = tier }) return end
  local session_id = state.session and state.session.id
  local selected_model = selected_setting(state, "model")
  local function apply(models, failure)
    if not state.session or state.session.id ~= session_id or selected_setting(state, "model") ~= selected_model then return end
    local options = require("forge.views.harness.model_options")
    local model = options.find(models, selected_model)
    if failure or not vim.tbl_contains(options.speeds(model, state.capability), tier) then
      state.configuration_error = failure or ("Model " .. tostring(selected_model) .. " does not support " .. tier .. " mode")
      notifications.error(state.configuration_error, "Harness speed")
      M.refresh_winbar()
      return
    end
    M.configure({ service_tier = tier })
  end
  if state.model_provider == state.session.provider and state.model_list then apply(state.model_list)
  else require("forge.views.harness.provider_catalog").models(false, apply) end
end

---@param tier "fast"|"ultrafast"
function M.toggle_service_tier(tier)
  local state = harness_state()
  M.configure_service_tier(selected_setting(state, "service_tier") == tier and "default" or tier)
end

function M.select_model(on_confirm)
  local state = harness_state()
  on_confirm = type(on_confirm) == "function" and on_confirm or function(value)
    M.configure(value)
  end
  local provider = state.session and state.session.provider or config.options.harness.provider
  local session_id = state.session and state.session.id
  local loading_owner = "harness-model-loading-" .. tostring(session_id)
  local loading = state.model_provider ~= provider or type(state.model_list) ~= "table"
  local function is_current()
    return harness_state() == state and state.session and state.session.id == session_id
      and state.session.provider == provider
      and (not loading or picker.is_open(loading_owner))
  end
  if state.capability.model_selection ~= true then
    notifications.warn("The current provider does not support model selection", "ForgeHarness")
    return
  end
  if not provider then
    M.report_uninitialized(state, "ForgeHarness")
    return
  end
  if loading then
    picker.open({ owner = loading_owner, host = picker_host(state), page_list = { {
      id = "model-loading", title = "Select Model", option_list = {}, empty_text = "Loading models...",
    } }, on_confirm = function() return false end })
  end
  local function open_model_picker(model_list)
    if not is_current() then return end
    loading = false
    local state = harness_state()
    local selected = M.prompt_selection(state)
    model_picker.open({
      host = picker_host(state),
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
  local selection = selected_settings(state)
  local options = require("forge.views.harness.model_options")
  local catalog = loaded_model_catalog(state)
  local model = options.find(catalog, selection.model)
  if model then
    selection.model, selection.effort = model.id, options.thinking(model, selection.effort)
  end
  return selection
end

---Use future defaults when the provider declares that it cannot edit an open binding.
local function resource_defaults_only(state, capability)
  local integration = state.capability.integration or {}
  return vim.iter(integration.limitations or {}):any(function(limitation)
    return limitation.id == capability and limitation.support == "unsupported"
  end)
end

function M.open_skill_picker(editor)
  local state = editor and editor.target.session or harness_state()
  local session_id = state.session and state.session.id
  if not (state.capability.catalog and state.capability.catalog.skill) then
    notifications.warn("The current provider does not advertise provider skills", "Harness skills")
    return
  end
  local shared_prompt = editor and require("forge.shared.prompt")
  local window = vim.api.nvim_get_current_win()
  provider_picker.open_skills({
    host = editor and { window_list = { window }, control_win = window } or picker_host(state),
    state = state,
    is_current = editor and shared_prompt.capture_owner(editor)
      or function() return harness_state() == state and (state.session and state.session.id) == session_id end,
    future_defaults = resource_defaults_only(state, "skill_mutation"),
    workspace = state.session and state.session.workspace,
    on_insert = function(text)
      if not editor then set_composer_text(state.composer_buf, text) return end
      if shared_prompt.current(editor) then
        local first = vim.api.nvim_buf_get_lines(editor.buffer, 0, 1, false)[1] or ""
        local prefix = first == "" and text or text .. " "
        vim.api.nvim_buf_set_text(editor.buffer, 0, 0, 0, 0, { prefix })
      end
    end,
  })
end

function M.open_mcp_picker(editor)
  local state = editor and editor.target.session or harness_state()
  local session_id = state.session and state.session.id
  local function owns_session()
    local current = harness_state()
    return current == state and (current.session and current.session.id) == session_id
  end
  if not (state.capability.catalog and state.capability.catalog.mcp) then
    notifications.warn("The current provider does not advertise MCP management", "Harness MCP")
    return
  end
  local window = vim.api.nvim_get_current_win()
  provider_picker.open_mcp({
    host = editor and { window_list = { window }, control_win = window } or picker_host(state),
    state = state,
    is_current = editor and require("forge.shared.prompt").capture_owner(editor) or owns_session,
    future_defaults = resource_defaults_only(state, "mcp_mutation"),
    workspace = state.session and state.session.workspace,
  })
end

function M.open_instruction_picker()
  local state = harness_state()
  local active = state.session
  if not active then
    M.report_uninitialized(state, "Harness instructions")
    return
  end
  local provider = active.provider
  if provider ~= "copilot" then
    local descriptor = provider and client.provider_map()[provider]
    local label = descriptor and descriptor.label or provider or "the current provider"
    notifications.error("/instructions is not supported for " .. label .. ".", "Harness instructions")
    return
  end
  local session_id = active.id
  provider_picker.open_instructions({
    host = picker_host(state),
    session_id = session_id,
    is_current = function()
      return harness_state() == state and state.session ~= nil and state.session.id == session_id
        and state.session.provider == provider
    end,
    open_source = function(path)
      require("forge.views.harness.source_actions").open_file(active.workspace, { path = path })
    end,
  })
end

---Use the same provider choices for a live chat and an unsent standalone prompt.
function M.choose_provider(host, current, choose)
  local option_list = {}
  local provider_map = client.provider_map()
  for _, provider in ipairs(require("forge.views.harness.model_options").providers()) do
    local provider_config = provider_map[provider]
    option_list[#option_list + 1] = {
      id = provider,
      label = provider_config.label,
      detail = (provider_config.detail or provider_config.label) .. (provider == current and " (current)" or ""),
      value = provider,
    }
  end
  table.sort(option_list, function(left, right) return left.label < right.label end)
  open_choice_picker(nil, "Select Harness", nil, option_list, choose, { host = host })
end

function M.select_provider(target_state)
  local state = target_state or harness_state()
  local harness = require("forge.views.harness")
  -- The picker opens while the session works; only the fork choice later requires an idle source.
  local refusal = harness.provider_open_refusal(state)
  if refusal then
    notifications.warn(refusal, "Harness provider")
    return
  end
  local source_session_id = state.session.id
  local workspace = state.session.workspace
  local composer_insert = vim.api.nvim_get_mode().mode:sub(1, 1) == "i"
  local function current_source()
    return (target_state or session.harness) == state and state.session and state.session.id == source_session_id
  end
  local current = state.session and state.session.provider or config.options.harness.provider
  M.choose_provider(picker_host(state), current,
    function(provider)
      if provider == current or not current_source() then return end
      local function destination_picker()
        if not current_source() then return end
        local provider_label = client.provider_map()[provider].label
        open_choice_picker(state, "Select Chat", provider_label, {
          { id = "fork", label = "Fork to " .. provider_label, value = "fork" },
          { id = "new", label = "New chat", value = "new" },
          { id = "resume", label = "Resume session…", value = "resume" },
        }, function(destination)
          if not current_source() then return end
          if destination == "fork" then
            harness.switch_provider(provider, { kind = "fork", insert = composer_insert }, state)
          elseif destination == "new" then
            harness.switch_provider(provider, { kind = "new", insert = composer_insert }, state)
          else
            require("forge.views.harness.session_picker").open(picker_host(state), {
              include = function(entry)
                return entry.provider == provider and session_navigation.same_workspace(entry.workspace, workspace)
              end,
              on_select = function(entry, selection)
                if not current_source() then return end
                if selection.action == "fork" then
                  notifications.warn("Switch to the session's provider before forking it.", "ForgeSessions")
                  return
                end
                local started = harness.switch_provider(provider, {
                  kind = "resume", session_id = entry.id, open_mode = selection.open_mode,
                  on_settled = selection.open_mode == "current" and selection.close or nil,
                }, state)
                if started and selection.open_mode == "tab" then selection.close() end
              end,
              on_cancel = destination_picker,
            })
          end
        end)
      end
      -- Returning focus to the composer selects its session again. Capture the selection after
      -- the picker closes so only later navigation invalidates the exchange lookup.
      picker.close(false, "user")
      if not current_source() then return end
      local source_selection = session.harness_selection()
      rpc.session.exchange_list(source_session_id, {},
        function(exchanges, request_error)
          if session.harness_selection() ~= source_selection or not current_source() then return end
          if not request_error and type(exchanges) == "table" and #exchanges == 0 then
            harness.switch_provider(provider, { kind = "new", insert = composer_insert }, state)
            return
          end
          if request_error then notifications.warn(request_error, "Harness provider") end
          destination_picker()
        end)
    end)
end

---@param action table
---@param submitted_text? string
---@param completed? fun(success: boolean, failure?: string)
---@param method? function
function M.task_transition(action, submitted_text, completed, method, target_state)
  local state = target_state or harness_state()
  -- Task requests flatten unknown fields into metadata, which resume and plan-review capture
  -- reject, so only a submission that actually selected attachments carries the field.
  if submitted_text and (action.action == "plan" or action.action == "goal") then
    local selected = attachment.capture(state.composer_buf).attachments
    if #selected > 0 then action.attachments = selected end
  end
  if state.host_error then notifications.error(state.execution_notice or state.host_error, "Harness task") return end
  if not state.session then M.report_uninitialized(state, "Harness task") return end
  local restore_draft
  local buffer = state.composer_buf
  if submitted_text and composer_text(buffer) == vim.trim(submitted_text) then
    dismiss_composer_completion(buffer)
    restore_draft = require("forge.views.harness.composer_draft").take(buffer,
      vim.api.nvim_buf_get_lines(buffer, 0, -1, false), attachment.capture(buffer).attachments,
      function() return harness_state() == state and state.composer_buf == buffer end)
  end
  local refresh = action.action == "permission" and function() M.refresh_winbar(state) end
    or function() M.render(state) end
  task_control.transition(state, action, refresh, function(failure, background, detail)
    -- A task change that committed before its dispatch failed consumed the submission; the host
    -- reports the failure, and offering the text again would invite a second, duplicate change.
    local committed = detail and detail.code == "task_change_committed_dispatch_failed"
    if failure and restore_draft and not committed then restore_draft() end
    -- A resume that finds the plan waiting on its acceptance questions opens them.
    if detail and detail.code == "task_awaiting_answer" and harness_state() == state then
      M.reopen_question(false)
    end
    if completed then completed(not failure, failure) end
    if not background then M.render(state) end
  end, method)
  if action.action == "permission" then M.refresh_winbar() end
end

function M.toggle_write()
  M.task_transition({ action = "permission", change = { kind = "toggle_write_enabled" } })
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
      if harness_state() == state then M.refresh_winbar() end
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
    elseif not detail or detail.code ~= "command_interrupted" then report_configuration_error(failure) end
    for _, request in ipairs(batch) do
      if request.completed then request.completed(not failure) end
    end
    M.send_configuration_batch(state, session_id, generation)
    M.refresh_winbar(state)
    M.render(state)
  end)
end

---@param next_config table
---@param completed? fun(applied: boolean)
configure_now = function(next_config, completed, target_state)
  local state = target_state or harness_state()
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
  M.refresh_winbar()
  M.send_configuration_batch(state, session_id, generation)
end

---@param next_config table
---@param completed? fun(applied: boolean)
function M.configure(next_config, completed, target_state)
  configure_now(next_config, completed, target_state)
end

--- Set the session's check editing permission through its command owner.
---@param state ForgeHarnessPresentationState
---@param enabled boolean
---@param completed? fun(applied: boolean)
function M.set_check_editing(state, enabled, completed)
  local session_id, generation, epoch = state.session.id, client.host_get_generation(), state.runtime_epoch
  rpc.active.check_editing_set(session_id, { enabled = enabled }, function(result, failure)
    if not state.session or state.session.id ~= session_id or state.runtime_epoch ~= epoch
      or client.host_get_generation() ~= generation then
      if completed then completed(false) end
      return
    end
    if failure then
      notifications.error(failure, "Harness checks")
    else
      state.check_editing = result.check_editing == true
      if harness_state() == state then M.refresh_winbar() end
    end
    if completed then completed(not failure)
    else synchronize_state(nil, state) end
  end)
end

---Toggle the session's tui-test permission through its command owner.
---@param state ForgeHarnessPresentationState
---@param completed? fun(applied: boolean)
function M.toggle_tui_test(state, completed)
  if not state.session or state.tui_test_pending then
    if completed then completed(false) end
    return
  end
  local session_id, generation, epoch = state.session.id, client.host_get_generation(), state.runtime_epoch
  state.tui_test_pending = true
  rpc.active.tui_test_toggle(session_id, {}, function(result, failure)
    state.tui_test_pending = nil
    if not state.session or state.session.id ~= session_id or state.runtime_epoch ~= epoch
      or client.host_get_generation() ~= generation then
      if completed then completed(false) end
      return
    end
    if failure then
      notifications.error(failure, "tui-test")
    else
      state.tui_test = result.tui_test == true
      if harness_state() == state then M.refresh_winbar() end
    end
    if completed then completed(not failure) end
  end)
end

local function close()
  local state = harness_state()
  queue_editor.remember(state, composer_text(state.composer_buf))
  local workspace = require("forge.views.harness.workspace")
  local closed, failure = workspace.detach(state)
  if not closed then
    workspace.attach(state)
    if failure then error(failure, 0) end
    return
  end
  recap.clear(state)
  local tab_count = vim.fn.tabpagenr("$")
  tabline.clear(state.timeline_tab)
  if tab_count > 1 then
    vim.cmd("tabclose")
  else
    if state.composer_win and vim.api.nvim_win_is_valid(state.composer_win) then
      vim.api.nvim_win_close(state.composer_win, true)
    end
    vim.cmd("enew")
  end
  state.transcript_win = nil
  state.composer_win = nil
end

---@param result table
---@param options? {present_questions?: boolean, on_execution_settled?: fun(ready: boolean, failure?: string)}
function M.activate_snapshot(result, options, target_state)
  local state = target_state or harness_state()
  local previous_session = state.session and state.session.id
  local previous_epoch = state.runtime_epoch
  if not snapshot.apply(state, result) then
    state.initial_snapshot_pending = nil
    M.render(state)
    return
  end
  local prepared = type(result.attachment) == "table" and result.attachment.request and result.attachment or nil
  state.startup_attachment = prepared
  state.input_baseline = prepared and prepared.input
  state.startup_publication = prepared and prepared.publication
  state.attachment_request_id = prepared and prepared.request_id
  state.execution_ready = prepared == nil or prepared.execution_ready == true
  local previous = state.on_execution_settled
  state.on_execution_settled = nil
  state.startup_failure = nil
  if state.startup_trace and state.execution_ready then state.startup_trace.execution(true) end
  if previous and (previous_session ~= state.session.id or previous_epoch ~= state.runtime_epoch) then
    previous(false, "Harness opening was replaced")
  else
    session_open.when_settled(state, previous)
  end
  session_open.when_settled(state, options and options.on_execution_settled)
  state.initial_snapshot_pending = nil
  if previous_session ~= state.session.id then state.queue, state.queue_edit = {}, nil end
  reconcile_approval_presentation(state)
  if previous_epoch ~= state.runtime_epoch or previous_session ~= state.session.id then
    require("forge.views.harness.plan_question").close(state)
  end
  M.render(state)
  -- A proven owner change in a retained view can leave uncertain offers to reconcile.
  if not prepared or previous_session == state.session.id and previous_epoch and previous_epoch ~= state.runtime_epoch then
    synchronize_state(nil, state)
  end
  if not options or options.present_questions ~= false then M.present_held_prompts(state) end
end

---Let a user discard an editor draft whose original command outcome was lost.
local function recover_unknown_input(state, entry)
  local owner, id, revision = state.input, entry.id, entry.revision
  local choices = { { label = "Discard local draft", value = "discard" } }
  open_choice_picker(state, "Unconfirmed submission", entry.error, choices, function(choice)
    if not choice then return end
    local current = owner and owner.entry_by_id[id]
    if state.input ~= owner or not current or current.revision ~= revision
      or not current.local_only or current.draft_state ~= "unknown" then
      notifications.warn("The original submission changed. Check the current queue.", "Harness message")
      return
    end
    input_state.discard_rejected(state, id)
  end, { empty_text = "No recovery choices" })
end

---Open the question or approval the selected session's snapshot holds, once its view is on screen.
function M.present_held_prompts(target_state)
  local state = target_state or harness_state()
  if not owns_focus(state) or M.typing_mode() then return end
  if not M.holds_question(state) then return end
  if picker.is_open() then
    picker.when_idle(function() M.present_held_prompts(state) end)
    return
  end
  M.release_held_popups()
  if picker.is_open() then return end
  M.present_approval(false, state)
  if picker.is_open() or state.approval_open then return end
  M.reconcile_question_presentation(state)
  local questions = require("forge.views.harness.questions")
  if not picker.is_open() and state.questions_auto_pending and questions.count(state) > 0 then
    state.questions_auto_pending = nil
    questions.open(state, picker_host(state))
  end
end

function M.quote_selection()
  local state = harness_state()
  local buffer, window = state.composer_buf, state.composer_win
  if vim.api.nvim_get_current_buf() ~= state.transcript_buf then return end
  if not window or not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= buffer then
    notifications.warn("The prompt window is unavailable.", "ForgeHarness")
    return
  end
  local ok, lines = pcall(require("forge.document_commands").selection_lines,
    state.presentation and state.presentation.transcript)
  if not ok then notifications.error(tostring(lines), "ForgeHarness") return end
  vim.cmd("normal! " .. vim.keycode("<Esc>"))
  vim.api.nvim_set_current_win(window)

  require("forge.views.harness.composer_draft").append_quote(buffer, window, lines)
end

---Build the Harness commands. The combined set supplies hints for both panes.
---@param pane? "transcript"|"composer"
---@return ForgeViewCommandSet
function M.command_set(pane)
  local set = command_set.new()
  command_set.register(set, "ask", M.quote_selection)
  command_set.register(set, "visual_line_with_gutter", function()
    local state = harness_state()
    local presentation = state.presentation
    if vim.api.nvim_get_current_buf() ~= state.transcript_buf or not presentation
      or not presentation.ready or presentation.closed or presentation.failure then return end
    presentation.selection.start()
  end)
  -- Composer keys wait for paste callbacks queued before them. Capture the queue control at the
  -- key so a later Stop reservation cannot change which pause a deferred submission follows.
  local function after_paste(action)
    return require("forge.views.harness.composer_draft").after_pending_paste(function()
      return harness_state().composer_buf
    end, function(origin)
      local state = harness_state()
      if state ~= origin.state or state.composer_buf ~= origin.buffer
        or (state.session and state.session.id) ~= origin.session_id or state.runtime_epoch ~= origin.runtime_epoch then
        notifications.warn("The Harness composer changed before the action ran. The draft was kept.", "ForgeHarness")
        return
      end
      input_state.under_fence(state, origin.fence, action)
    end, function()
      local state = harness_state()
      return { state = state, buffer = state.composer_buf, session_id = state.session and state.session.id,
        runtime_epoch = state.runtime_epoch, fence = input_state.control_fence(state) }
    end)
  end
  command_set.register(set, "edit_queued", after_paste(function() M.edit_queued(-1) end))
  command_set.register(set, "next_queued", after_paste(function() M.edit_queued(1) end))
  command_set.register(set, "submit", after_paste(M.submit))
  command_set.register(set, "queue", after_paste(M.queue_submit))
  command_set.register(set, "steer", after_paste(M.steer_submit))
  command_set.register(set, "retry_input", function()
    local state = harness_state()
    if state.queue_edit then
      notifications.error("Finish editing the queued message before retrying", "Harness message")
      return
    end
    for _, entry in ipairs(state.queue or {}) do
      if M.retries(entry) then
        if entry.local_only and entry.draft_state == "unknown" then recover_unknown_input(state, entry)
        else input_state.retry(state, entry) end
        return
      end
    end
    -- An interrupt pauses the queue; with no failed message to retry, the key resumes it.
    if state.input and state.input.suspended and #(state.queue or {}) > 0 then input_state.resume(state) end
  end)
  command_set.register(set, "cancel", function()
    local state = harness_state()
    local buffer = state.composer_buf
    if vim.api.nvim_get_current_buf() ~= buffer then M.cancel_turn() return end
    local session_id, epoch = state.session and state.session.id, state.runtime_epoch
    local agent_id = state.selected_agent_run_id
    local reserved = M.reserve_stop()
    -- Run behind any paste and submit callbacks queued by earlier keys. Unlike submit, Stop is
    -- independent of edits made to the draft while the callback was waiting.
    vim.schedule(function()
      if state == harness_state() and state.composer_buf == buffer and vim.api.nvim_buf_is_valid(buffer)
        and (state.session and state.session.id) == session_id and state.runtime_epoch == epoch
        and state.selected_agent_run_id == agent_id then
        M.cancel_turn(reserved)
      elseif reserved then
        M.withdraw_reserved_stop(reserved)
      end
    end)
  end)
  command_set.register(set, "interrupt", M.interrupt_turn, { bind_while_disabled = true, enabled = function(context)
    if context.can_interrupt_steering then return context.can_interrupt_steering() end
    return M.can_interrupt_steering(harness_state())
  end })
  command_set.register(set, "toggle_write", M.toggle_write)
  command_set.register(set, "previous_prompt", function() M.jump_prompt(-1) end)
  command_set.register(set, "next_prompt", function() M.jump_prompt(1) end)
  command_set.register(set, "toggle_activity", function()
    local presentation = harness_state().presentation
    if presentation and presentation.expand_gap("toggle") then return end
    M.toggle_activity()
  end)
  command_set.register(set, "open_active", function()
    local state = harness_state()
    if not state.session or state.initial_snapshot_pending then
      M.report_uninitialized(state, "ForgeHarness")
    elseif session.active_session_id() == state.session.id then
      session.deactivate_session(state.session.id)
    else
      M.activate_for_editor(state)
    end
  end)
  command_set.register(set, "fork_at", function()
    if admit_composer_input(harness_state()) then M.open_fork_at_picker() end
  end)
  command_set.register(set, "aside", function()
    local state = harness_state()
    local buffer, window = state.composer_buf, state.composer_win
    if not (buffer and window and vim.api.nvim_win_is_valid(window)) then return end
    if state.queue_edit or state.selected_agent_run_id then
      notifications.warn("Compose /btw in the main Harness prompt outside queued editing", "ForgeHarness")
      return
    end
    if not admit_composer_input(state) then return end
    if not session_fork.supported(state.capability) then
      notifications.warn("The current provider does not support session fork", "ForgeHarness")
      return
    end
    vim.api.nvim_set_current_win(window)
    local first_line = vim.api.nvim_buf_get_lines(buffer, 0, 1, false)[1]
    if first_line == "/btw" then
      vim.api.nvim_buf_set_text(buffer, 0, #first_line, 0, #first_line, { " " })
    elseif not first_line:match("^/btw%s") then
      vim.api.nvim_buf_set_text(buffer, 0, 0, 0, 0, { "/btw " })
    end
    vim.api.nvim_win_set_cursor(window, { vim.api.nvim_buf_line_count(buffer), 0 })
    vim.cmd.startinsert({ bang = true })
  end)
  command_set.register(set, "open_artifact", M.open_artifact_picker)
  command_set.register(set, "compact", function()
    local state = harness_state()
    if admit_composer_input(state) and admit_execution(state) then M.compact() end
  end)
  command_set.register(set, "status_details", function()
    local presentation = harness_state().presentation
    if presentation then presentation.status_view:open_details() end
  end)
  command_set.register(set, "agent", M.open_agent_picker)
  command_set.register(set, "rename_session", M.open_rename_session)
  command_set.register(set, "sessions", M.open_session_picker)
  command_set.register(set, "last_session", M.open_last_session)
  command_set.register(set, "info", M.open_info_picker)
  command_set.register(set, "background", M.open_background_picker)
  command_set.register(set, "open_timeline", function(context)
    local presentation = harness_state().presentation
    if context and context.primary and presentation and presentation.expand_gap("open") then return end
    M.open_timeline_entry()
  end)
  command_set.register(set, "timeline_back", function()
    local jump = require("forge.infra.jump")
    if jump.back(vim.api.nvim_get_current_win()) then return end
    local state = harness_state()
    local target = state.presentation and state.presentation.timeline_back_target()
    if target then
      M.select_agent(target, "back")
    else
      jump.native_back()
    end
  end)
  for _, action in ipairs({ "toggle_visibility", "toggle_presentation", "toggle_context" }) do
    command_set.register(set, action, function()
      local presentation = harness_state().presentation
      if presentation then presentation.toggle_diff(action) end
    end)
  end
  command_set.register(set, "reopen_question", M.reopen_question)
  command_set.register(set, "model", M.select_model)
  command_set.register(set, "effort_down", function() M.change_effort(-1) end)
  command_set.register(set, "effort_up", function() M.change_effort(1) end)
  command_set.register(set, "close", close)
  if pane == "transcript" then
    for _, id in ipairs({ "submit", "queue", "steer", "retry_input", "edit_queued", "next_queued" }) do
      command_set.unregister(set, id)
    end
  elseif pane == "composer" then
    for _, id in ipairs({ "ask", "visual_line_with_gutter", "compact", "open_timeline", "timeline_back",
      "toggle_visibility", "toggle_presentation", "toggle_context" }) do
      command_set.unregister(set, id)
    end
  end
  return set
end

---@param buf integer
function M.attach_transcript(buf, target_state)
  if not buf or not vim.api.nvim_buf_is_valid(buf) then return end
  local state = target_state or harness_state()
  for _, key in ipairs(keymap_setup.view_keys_for("harness", "open_timeline")) do
    pcall(vim.keymap.del, "n", key, { buffer = buf })
  end
  state.command_set = M.command_set()
  keymap_setup.setup_view_keymaps(buf, "harness", M.command_set("transcript"))
end

---Share session commands without overriding native editing with transcript-only actions.
---@return ForgeViewCommandSet
function M.composer_command_set()
  local set = M.command_set("composer")
  command_set.register(set, "history_previous", function()
    if not navigate_composer_completion("select_prev") then prompt_history.previous() end
  end)
  command_set.register(set, "history_next", function()
    if not navigate_composer_completion("select_next") then prompt_history.next() end
  end)
  command_set.register(set, "delete_completed_path", require("forge.shared.prompt").delete_path_or_character)
  return set
end

---The composer always belongs to Main. Child timelines are read-only.
---@param state ForgeHarnessPresentationState
function M.attach_prompt(state)
  local buffer = state.composer_buf
  if not (buffer and vim.api.nvim_buf_is_valid(buffer)) then return end
  local shared_prompt = require("forge.shared.prompt")
  local previous = shared_prompt.get(buffer)
  if previous and previous.target.session == state then
    previous.target.window = state.composer_win
    return
  end
  local set = M.composer_command_set()
  ---@type ForgePromptTarget
  local target = { kind = "main", session = state, composer = true }
  target.window = state.composer_win
  target.is_current = function()
    return state.composer_buf == buffer
  end
  target.resize = function()
    if state.composer_win then layout.resize_composer(buffer, state.composer_win) end
  end
  shared_prompt.attach(buffer, target, set)
end

function M.attach(target_state)
  local state = target_state or harness_state()
  local baseline = state.input_baseline
  state.input_baseline = nil
  local adopting_baseline = baseline ~= nil
  input_state.attach(state, function()
    if not adopting_baseline then schedule_render(state) end
    if queue_editor.delivered(state) then
      vim.schedule(function() M.settle_delivered_edit(state) end)
    end
  end, baseline)
  adopting_baseline = false
  local composer_buffer = state.composer_buf
  M.attach_prompt(state)
  attachment.decorate(state.transcript_buf)
  local edit = state.queue_edit
  if edit and edit.buffer ~= composer_buffer then
    set_composer_text(composer_buffer, edit.drafts[edit.entry] or edit.entry.text,
      edit.attachments[edit.entry] or edit.entry.attachments,
      edit.placement and edit.placement[edit.entry] or edit.entry.placement)
    edit.buffer = composer_buffer
  end
  vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI", "BufLeave", "BufWipeout" }, {
    group = vim.api.nvim_create_augroup("ForgeQueueEdit" .. composer_buffer, { clear = true }),
    buffer = composer_buffer,
    callback = function(event)
      if state.composer_buf ~= composer_buffer or not state.queue_edit
        or not vim.api.nvim_buf_is_valid(composer_buffer) then return end
      queue_editor.remember(state, composer_text(composer_buffer))
      if event.event == "TextChanged" or event.event == "TextChangedI" then render_status_hint(state) end
    end,
  })
  if client.host_is_accepting() then state.host_error = nil end
  state.command_set = M.command_set()
  M.attach_transcript(state.transcript_buf, state)
  require("forge.views.harness.composer_interrupt").attach(composer_buffer,
    function() return harness_state() == state and state.composer_buf == composer_buffer end,
    function(reserved) M.cancel_turn(reserved) end, M.reserve_stop, M.withdraw_reserved_stop)
  if state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win) then
    require("forge.views.harness.workspace").attach(state)
  end
  prompt_history.attach(state.composer_buf)
  if state.unsubscribe then state.unsubscribe() end
  state.unsubscribe = client.session_events_subscribe(function(event, payload, event_session_id)
    if event_session_id and (not state.session or state.session.id ~= event_session_id) then return end
    local ok, failure = xpcall(function() on_event(state, event, payload) end, debug.traceback)
    if not ok then
      diagnostic.set(state, "sync_error", "Presentation failed: " .. tostring(failure),
        { owner = state.session and state.session.id or "presentation", category = "internal", severity = "error", recovery = "reconnect" })
      notifications.error(state.sync_error, "ForgeHarness")
      pcall(M.refresh_winbar, state)
    end
  end)
  if state.startup_publication then
    client.adopt_live_publication({ session = state.session, live_publication = state.startup_publication,
      timeline_revision = state.timeline_revision })
    state.startup_publication = nil
  end
end

---@param observer? fun(lines: string[])
function M._set_render_observer_for_test(observer)
  render_observer_for_test = observer
end

return M
