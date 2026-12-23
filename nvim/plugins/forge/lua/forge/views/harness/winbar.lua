local activity = require("forge.views.harness.activity")
local approval = require("forge.views.harness.approval")
local client = require("forge.client")
local composer_draft = require("forge.views.harness.composer")
local context_status = require("forge.views.harness.context_status")
local diagnostic = require("forge.views.harness.diagnostic")
local keymap_setup = require("forge.shared.keymap_setup")
local model_selection = require("forge.views.harness.model_selection")
local perf = require("forge.infra.perf")
local presentation = require("forge.views.harness.presentation")
local queue_editor = require("forge.views.harness.queue_editor")
local session = require("forge.session")
local tabline = require("forge.views.harness.tabline")
local task_control = require("forge.views.harness.task")
local winbar = require("forge.shared.winbar")

local M = {}

function M.can_interrupt_steering(state)
  return not state.selected_agent_run_id and not state.stop_request_id
    and state.presentation ~= nil and state.presentation.can_interrupt_steering == true
end

---Interrupt the observed root turn and give its pending steering first delivery.

local function selected_agent_run(state)
  if not state.selected_agent_run_id then return nil end
  for _, run in ipairs((state.agent and state.agent.run) or {}) do
    if run.id == state.selected_agent_run_id then return run end
  end
  return nil
end

---@param state ForgeHarnessPresentationState
local function root_model_status(state)
  local active = assert(state.session)
  local catalog = state.model_provider == active.provider and state.model_list or nil
  return require("forge.render.harness.model_status").selection(active, model_selection.selected_settings(state), catalog)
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

---@param state ForgeHarnessPresentationState
---@return { text: string, group: string }[]
local function status_text(state)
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
  local status = status_text(state)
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

function M.refresh(target_state)
  local state = target_state or session.harness
  local active = session.active_session_status()
  if active and state.session and state.session.id == active.id and not state.initial_snapshot_pending then
    local model = M.session_model_status(state)
    if model ~= active.model_status then session.activate_session(active.id, model) end
  end
  if state.command_set then write_winbar(state) end
  M.render_status_hint(state)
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
  local state = session.harness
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
      and queue_editor.staging(state, composer_draft.trimmed_text(state.composer_buf), recoverable) or nil,
    queue_pause_hint = M.paused_queue_hint(state),
  }
end

function M.render_status_hint(state)
  if state.initial_snapshot_pending then return end
  if state.presentation and state.presentation.transcript
    and state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win) then
    state.presentation.status_view:render(status_context(state), state.command_set)
  end
end

function M.render(target_state)
  local started = perf.timing_enabled() and perf.now() or nil
  local state = target_state or session.harness
  if state.transcript_buf and state.session then perf.watch_view(state.transcript_buf, state.session.id) end
  presentation.render(state, {
    refresh_winbar = M.refresh, render_status_hint = M.render_status_hint, write_winbar = write_winbar,
    status_context = function() return status_context(state), state.command_set end,
    render = M.render,
  })
  if started then
    local fields = { elapsed_ms = perf.elapsed_ms(started), session_id = state.session and state.session.id }
    if perf.enabled("harness") then perf.event("harness", "ui.render", fields)
    else perf.diagnostic("ui.render", fields) end
  end
end

function M.schedule_render(state)
  -- Transport events normally arrive on the main loop already. Coalesce their
  -- presentation work too, so a burst does not render between every queue delta.
  if state.render_pending then return end
  state.render_pending = true
  vim.schedule(function()
    state.render_pending = false
    M.render(state)
  end)
end

return M
