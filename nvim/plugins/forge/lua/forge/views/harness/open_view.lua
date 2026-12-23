local activity = require("forge.views.harness.activity")
local attachment = require("forge.shared.prompt.attachment")
local composer_draft = require("forge.views.harness.composer")
local prompt_history = require("forge.views.harness.prompt_history")
local M = {}

local client = require("forge.client")
local provider_preference = require("forge.harness.provider_preference")
local config = require("forge.infra.config")
local winbar = require("forge.views.harness.winbar")
local prompt_submission = require("forge.views.harness.prompt_submission")
local layout = require("forge.views.harness.layout")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local session_navigation = require("forge.views.harness.session_navigation")
local session_open = require("forge.views.harness.session_open")
local saved_transcript = require("forge.views.harness.saved_transcript")
local provider_switch_sequence = 0

local function valid_window(win) return win and vim.api.nvim_win_is_valid(win) end

---@class ForgeHarnessStartActivation
---@field open_mode? "current"|"tab"
---@field insert? boolean
---@field on_settled? fun() Runs once the activated session is on screen.
---@field on_ready? fun(result: table)
---@field on_error? fun(failure: string)

---@param state ForgeHarnessPresentationState
---@param result table
---@param activation? ForgeHarnessStartActivation
local function apply_snapshot(state, result, activation)
  activation = activation or {}
  -- `state` issued the request, so it is the activation's source even when the user has selected
  -- another tab meanwhile; focus follows only when it is still selected.
  session_navigation.activate(result, {
    state = activation.open_mode ~= "tab" and state or nil,
    source_state = state,
    interaction_mode = "reconcile",
    open_mode = activation.open_mode,
    focus = session.selected_harness() == state
      and (activation.open_mode ~= "tab" or state.timeline_tab == vim.api.nvim_get_current_tabpage()),
    insert = activation.insert,
    on_settled = activation.on_settled,
  })
end

local function finish_start(state, result, start_error, callback)
  local startup = state.startup_trace
  if start_error then
    if startup then startup.finish("failed", { error = start_error }) end
    state.initial_snapshot_pending = nil
    if callback and callback.on_error then
      callback.on_error(start_error)
    else
      -- Keep the failure as state: a transient notification alone leaves every later command
      -- reporting that Harness is still initializing.
      state.start_failure = start_error
      notifications.error("Harness failed to start: " .. start_error, "ForgeHarness")
      winbar.render(state)
    end
    return
  end
  state.start_failure = nil
  if startup then startup.mark("snapshot.apply.begin") end
  apply_snapshot(state, result, callback)
  if startup then startup.mark("snapshot.apply.end") end
  if callback and callback.on_ready then callback.on_ready(result) end
end

---@param state ForgeHarnessPresentationState
---@param target_session_id? string
---@param callback? ForgeHarnessStartActivation
---@param require_live? boolean
local function start(state, target_session_id, callback, require_live)
  local tab, window, buffer = assert(state.timeline_tab), assert(state.transcript_win), assert(state.transcript_buf)
  local startup = state.startup_trace
  local composer, composer_buffer = assert(state.composer_win), assert(state.composer_buf)
  local session_id = state.session and state.session.id
  local function failed(failure) finish_start(state, nil, failure, callback) end
  session_open.open({
    destination = { tab = tab, window = window, buffer = buffer },
    expected_id = target_session_id,
    owns_destination = function()
      return state.transcript_buf == buffer and state.composer_win == composer and state.startup_trace == startup
        and (state.session and state.session.id) == session_id and valid_window(composer)
        and vim.api.nvim_win_get_buf(composer) == composer_buffer
    end,
    startup = startup,
    live = function(result) finish_start(state, result, nil, callback) end,
    saved = not require_live and function(result, current, settle)
      saved_transcript.prepare(result, current, function(view, failure)
        settle()
        if not view then failed(assert(failure)) return end
        local installed, install_failure = session_navigation.install_saved(state, view)
        if not installed then
          saved_transcript.release(view)
          failed(install_failure or "Could not replace Harness with the saved transcript")
          return
        end
        state.initial_snapshot_pending = nil
        if callback and callback.on_settled then callback.on_settled() end
        if startup then startup.finish("saved") end
      end)
    end or nil,
    failed = failed,
    abandoned = function()
      if startup then startup.finish("closed_before_ready") end
      if callback and callback.on_settled then callback.on_settled() end
    end,
  }, true)
end

---@param target_session_id? string Explicit destination when reopening the active session.
---@param require_live? boolean
---@param activation? ForgeHarnessStartActivation
function M.open(target_session_id, require_live, activation)
  local saved = not require_live and saved_transcript.in_tab(vim.api.nvim_get_current_tabpage())
  if saved and (not target_session_id or saved.session.id == target_session_id) then
    session_navigation.retry_saved(saved)
    return
  end
  local state = session.harness
  if valid_window(state.composer_win) then
    if activation and activation.on_error then
      activation.on_error("Another Harness view is already open")
      return
    end
    -- A view whose host stopped resumes its saved session in place.
    M.reconnect(state, require_live)
    vim.api.nvim_set_current_win(state.composer_win)
    return
  end
  local stopped_initial = not target_session_id and client.stopped_initial_session_id()
  if stopped_initial and session.harness_by_id[stopped_initial] then
    session_navigation.resume(stopped_initial, { open_mode = "tab" })
    return
  end
  -- A reopen can run before the previous tab's WinClosed cleanup.
  local detached, failure = require("forge.views.harness.workspace").detach(state)
  if not detached then
    if activation and activation.on_error then
      activation.on_error(failure or "Harness presentation cleanup did not complete")
      return
    end
    notifications.error(failure or "Harness presentation cleanup did not complete", "ForgeHarness")
    return
  end
  if state.startup_trace then state.startup_trace.finish("superseded") end
  local startup = require("forge.harness_startup_log").begin({ workspace = vim.fn.getcwd() })
  state.startup_trace = startup
  state.initial_snapshot_pending = true
  local retained_session = state.session and state.transcript_buf and state.composer_buf
    and vim.api.nvim_buf_is_valid(state.transcript_buf) and vim.api.nvim_buf_is_valid(state.composer_buf)
  target_session_id = target_session_id or (retained_session and state.session.id or nil)
  local timeline_key = target_session_id or ("initial-pending-" .. tostring(vim.uv.hrtime()))
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab =
    layout.open(timeline_key, "tab")
  layout.attach_auto_height(state.composer_buf, state.composer_win)
  layout.attach_scroll_boundary(state.transcript_buf, state.transcript_win)
  winbar.render()
  startup.mark("layout.ready")
  if target_session_id and state.host_error then
    state.initial_snapshot_pending = nil
    if M.reconnect(state, require_live) then
      startup.finish("reconnecting")
      vim.api.nvim_set_current_win(state.composer_win)
      return
    end
    state.initial_snapshot_pending = true
  end
  start(state, target_session_id, activation, require_live)
  if valid_window(state.composer_win) then vim.api.nvim_set_current_win(state.composer_win) end
end

---Focus or reopen the explicitly activated session, if one is bound.
---@param on_open? fun(state: ForgeHarnessPresentationState)
---@return boolean
function M.open_active(on_open)
  local session_id = session.active_session_id()
  if not session_id then return false end
  local target = session.harness_by_id[session_id]
  if target and target.session and target.session.id == session_id then
    session.select_harness(target)
    M.open(session_id, on_open ~= nil)
    if on_open then on_open(target) end
  else
    session_navigation.resume(session_id, { on_open = on_open })
  end
  return true
end

---Describe the pending work that keeps this view on its current session.
---@param state ForgeHarnessPresentationState
---@return string? work A phrase such as "a running turn", or nil when the session holds none.
function M.session_pending_work(state)
  if state.switching_provider == true then return "a provider switch in progress" end
  local status_kind = not state.host_error and state.status and state.status.kind
  if status_kind == "awaiting_approval" then return "a turn waiting for an approval" end
  if activity.busy(state) then return "a running turn" end
  if (state.status and state.status.kind == "finalizing") == true then return "a turn that is still finishing" end
  local queued = #(state.queue or {})
  if queued == 1 then return "a queued prompt" end
  if queued > 1 then return queued .. " queued prompts" end
  if #(state.pending_steer or {}) > 0 then return "a steering prompt that is still being sent" end
  if #(state.pending_submit or {}) > 0 or #(state.pending_handoff or {}) > 0 then
    return "a prompt that is still being submitted"
  end
end

---Explain why this tab cannot leave its current session for another provider.
---@return string?
function M.provider_switch_refusal(target_state)
  local state = target_state or session.harness
  if state.session == nil then
    return "Cannot switch providers yet: Harness is still opening this tab's session."
  end
  if state.state_sync_pending then
    return "Cannot switch providers yet: Harness is still loading this tab's session."
  end
  local work = M.session_pending_work(state)
  if work then
    return ("Cannot switch providers yet: this tab has %s. Finish or cancel it first."):format(work)
  end
  local buffer = state.composer_buf
  if buffer and require("forge.shared.prompt.attachment").pending(buffer) then
    return "Cannot switch providers yet: this tab is still importing an attachment."
  end
  if buffer and vim.api.nvim_buf_is_valid(buffer)
    and vim.trim(table.concat(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), "\n")) ~= "" then
    return "Cannot switch providers yet: this tab has an unsent draft. Submit or clear it first."
  end
end

---Explain why this tab cannot open a new chat or resume another session. A busy source keeps
---running in the background, so only a missing or still-loading session refuses here.
---@return string?
function M.provider_open_refusal(target_state)
  local state = target_state or session.harness
  if state.session == nil then
    return "Cannot switch providers yet: Harness is still opening this tab's session."
  end
  if state.state_sync_pending then
    return "Cannot switch providers yet: Harness is still loading this tab's session."
  end
  if state.switching_provider == true then
    return "Cannot switch providers yet: this tab has a provider switch in progress. Wait for it to finish."
  end
end

---@return boolean
function M.provider_switch_available()
  return M.provider_switch_refusal() == nil
end

---Resume this view's saved session after its host stops, keeping the composer draft unsent.
---@param state ForgeHarnessPresentationState
---@param require_live? boolean
---@return boolean handled False when the view is not waiting for its host; true when the return
---  started, is already running, or was refused with its reason reported.
function M.reconnect(state, require_live)
  local saved = state.diagnostic and state.diagnostic.host_error
  if not (state.host_error and saved and saved.text == state.host_error and saved.recovery == "reconnect"
    and state.session and state.session.id) then
    return false
  end
  if state.switching_provider then return true end
  local session_id = state.session.id
  state.switching_provider, state.switch_notice = true, "Reconnecting Harness"
  winbar.render(state)
  local composer_insert = state.composer_win ~= nil and vim.api.nvim_get_current_win() == state.composer_win
    and vim.fn.mode(1):sub(1, 1) == "i"
  local function settle() state.switching_provider, state.switch_notice = false, nil end
  start(state, session_id, {
    open_mode = "current",
    insert = composer_insert,
    on_settled = settle,
    on_ready = function()
      settle()
      winbar.render(state)
    end,
    on_error = function(reconnect_error)
      settle()
      notifications.error("Failed to reconnect Harness: " .. reconnect_error, "ForgeHarness")
      winbar.render(state)
    end,
  }, require_live)
  return true
end

---@class ForgeHarnessProviderDestination
---@field kind "new"|"resume"|"fork" A fork starts a fresh native conversation for the provider,
---  seeded by a one-time handoff of the source chat, and needs an idle source.
---@field session_id? string
---@field open_mode? "current"|"tab" Place the destination in the current view by default.
---@field insert? boolean Restore the composer's mode when opening a new chat.
---@field on_settled? fun() Dismiss the picker once the destination replaces the source panes.
---@field persist_default? boolean Save `provider` as the default provider once the switch succeeds.
---  Defaults to true, for an explicit provider choice. A caller that only follows a chosen
---  session to its provider passes false, so resuming a session never changes the default.

---Open a destination with its own provider on the current host.
---@param provider string
---@param destination ForgeHarnessProviderDestination
---@return boolean started
function M.switch_provider(provider, destination, target_state)
  local state = target_state or session.harness
  if not destination or (destination.kind ~= "new" and destination.kind ~= "resume" and destination.kind ~= "fork")
    or (destination.kind == "resume" and not destination.session_id) then
    notifications.error("Select a new chat, a fork, or a session to resume", "Harness provider")
    return false
  end
  local provider_config = client.provider_map()[provider]
  if (not provider_config or provider_config.selectable == false) and destination.persist_default ~= false then
    notifications.error("Unknown Harness provider: " .. tostring(provider), "Harness provider")
    return false
  end
  -- Only a fork reads the source conversation, so only a fork needs it idle. New and resume
  -- leave a busy source running in the background.
  local refusal = destination.kind == "fork" and M.provider_switch_refusal(state) or M.provider_open_refusal(state)
  if refusal then
    notifications.warn(refusal, "Harness provider")
    return false
  end
  local source_id = state.session.id
  local source_epoch, source_tab = state.runtime_epoch, state.timeline_tab
  if provider == state.session.provider then return false end
  local provider_label = provider_config and provider_config.label or tostring(provider)
  local transcript_buffer = state.transcript_buf
  local open_mode = destination.open_mode or "current"
  local diagnostic = require("forge.views.harness.diagnostic")
  local preference_sequence
  if destination.persist_default ~= false then
    provider_switch_sequence = provider_switch_sequence + 1
    preference_sequence = provider_switch_sequence
  end
  diagnostic.set(state, "switch_failure", nil)
  state.switching_provider, state.switch_notice = true, "Switching Harness to " .. provider_label
  winbar.render(state)

  local function settle()
    state.switching_provider, state.switch_notice = false, nil
    if destination.on_settled then destination.on_settled() end
    if open_mode == "tab" then winbar.render(state) end
  end

  local function failed(failure)
    local message = ("Switching to %s failed: %s"):format(provider_label, failure)
    diagnostic.set(state, "switch_failure", message,
      { category = "provider", severity = "error", recovery = "switch", clear_when = "next provider switch" })
    notifications.error(message, "Harness provider")
    winbar.render(state)
  end

  local function save_default()
    if preference_sequence ~= provider_switch_sequence then return end
    provider_preference.save(provider, function(saved, save_error)
      if preference_sequence ~= provider_switch_sequence then return end
      if saved then
        config.options.harness.provider = provider
      else
        notifications.error(save_error or "Failed to save provider preference", "Harness provider")
      end
    end)
  end
  local on_execution_settled = destination.persist_default ~= false
    and function(ready) if ready then save_default() end end or nil
  if destination.kind == "resume" then
    session_navigation.resume(destination.session_id, {
      open_mode = open_mode, on_settled = settle, on_execution_settled = on_execution_settled, on_failed = failed,
      on_abandoned = settle,
    })
    return true
  end

  local startup = require("forge.harness_startup_log").begin({ workspace = state.session.workspace,
    operation = destination.kind == "fork" and "fork" or "new" })
  local generation = client.host_is_accepting() and client.host_get_generation() or nil
  local requested = valid_window(state.transcript_win) and session_open.attachment(state.transcript_win) or nil

  local function complete(result, request_error)
    local current_host = generation == nil or generation == client.host_get_generation()
    if not current_host or not state.session or state.session.id ~= source_id or state.runtime_epoch ~= source_epoch
      or state.timeline_tab ~= source_tab or state.transcript_buf ~= transcript_buffer or not valid_window(state.composer_win) then
      if current_host then session_open.release_attachment(result, requested) end
      startup.finish("abandoned")
      settle()
      return
    end
    if not request_error and result and not session_open.bind_attachment(result, requested) then
      request_error = "Harness returned a document for a different opening"
    end
    if request_error or not (result and result.session and result.session.id) then
      session_open.release_attachment(result, requested)
      startup.finish("failed", { error = request_error })
      settle()
      failed(request_error or "Harness returned no destination session")
      return
    end
    local focus = session.selected_harness() == state and state.timeline_tab == vim.api.nvim_get_current_tabpage()
    local insert = destination.insert
    if insert == nil then
      insert = focus and vim.api.nvim_get_current_win() == state.composer_win
        and vim.api.nvim_get_mode().mode:sub(1, 1) == "i"
    end
    if open_mode == "tab" then settle() end
    session_navigation.activate(result, {
      source_state = state, open_mode = open_mode, focus = focus, insert = insert, startup = startup,
      on_execution_settled = on_execution_settled,
      on_settled = open_mode == "current" and settle or nil,
    })
  end

  client.session_create({
    source_session_id = source_id, provider = provider, name = "", attachment = requested,
    fork = destination.kind == "fork" or nil,
  }, complete)
  return true
end

---@class ForgeHarnessNewSessionOptions
---@field open_mode? "current"|"tab"
---@field initial_prompt? string|ForgePromptDraft
---@field prompt_completed? fun(failure?:string)
---@field expected_workspace? string
---@field selection? ForgeNewSessionSelection
---@field reuse_empty_tab? boolean
---@field restore_draft? fun(): boolean Restore the source command if the destination cannot take its prompt.

---@param name? string
---@param options? ForgeHarnessNewSessionOptions
function M.new_session(name, options)
  local source_state = session.harness
  local restore_draft = options and options.restore_draft
  local completed = options and options.prompt_completed
  local expected = options and options.expected_workspace
  local function rejected(reason)
    if restore_draft then restore_draft() end
    if completed then completed(reason) end
  end
  local startup = require("forge.harness_startup_log").begin({ workspace = vim.fn.getcwd(), operation = "new" })
  local source_session_id = source_state.session and source_state.session.id or nil
  local replace_current = options and options.open_mode == "current"
    and source_state.timeline_tab and vim.api.nvim_tabpage_is_valid(source_state.timeline_tab)
    and valid_window(source_state.transcript_win) and valid_window(source_state.composer_win)
  local pending = not replace_current
    and session_navigation.begin_new(name, options and options.open_mode, options and options.reuse_empty_tab) or nil
  local target_state = pending and pending.state or source_state
  if pending then target_state.startup_trace = startup end
  target_state.new_session_attempt = startup
  local target_buffer, target_composer = target_state.transcript_buf, target_state.composer_buf
  local target_tab, target_epoch = target_state.timeline_tab, target_state.runtime_epoch
  local target_session_id = target_state.session and target_state.session.id
  local generation = client.host_is_accepting() and client.host_get_generation() or nil
  local requested = valid_window(target_state.transcript_win) and session_open.attachment(target_state.transcript_win) or nil
  -- `/new` focuses its new tab's composer, whose entry leaves Insert mode. `/clear` keeps the
  -- focused composer, so it leaves Insert mode here, when submitted; the host's later reply keeps
  -- whatever mode the user has entered since.
  if replace_current and vim.api.nvim_get_current_win() == source_state.composer_win then vim.cmd("stopinsert") end
  startup.mark("layout.ready")
  startup.mark("session.new.dispatch")
  local selection = options and options.selection
  client.session_create({
    source_session_id = source_session_id, workspace = expected, name = name, provider = selection and selection.provider,
    model = selection and selection.model, reasoning_effort = selection and selection.reasoning_effort,
    attachment = requested,
  }, function(result, request_error)
    local current_host = generation == nil or generation == client.host_get_generation()
    local current_attempt = target_state.new_session_attempt == startup
    if current_attempt then target_state.new_session_attempt = nil end
    if not current_host or not current_attempt or target_state.transcript_buf ~= target_buffer
      or target_state.composer_buf ~= target_composer or target_state.timeline_tab ~= target_tab
      or target_state.runtime_epoch ~= target_epoch or (target_state.session and target_state.session.id) ~= target_session_id
      or not target_buffer or not vim.api.nvim_buf_is_valid(target_buffer)
      or not target_tab or not vim.api.nvim_tabpage_is_valid(target_tab) then
      if current_host then session_open.release_attachment(result, requested) end
      startup.finish("abandoned")
      rejected("Harness destination changed before the new session was ready")
      return
    end
    if not request_error and (not result or not session_open.bind_attachment(result, requested)) then
      request_error = "Harness returned a document for a different opening"
    end
    startup.mark("session.new.received", { session_id = result and result.session and result.session.id,
      success = request_error == nil })
    if request_error then
      startup.finish("failed")
      -- The host created no session, so remove the pending view and report the refusal.
      if pending then session_navigation.fail_pending(pending, request_error, "ForgeHarness")
      else notifications.error(request_error, "ForgeHarness") end
      rejected(request_error)
      return
    end
    startup.mark("snapshot.apply.begin")
    target_state.startup_trace = startup
    if pending then
      session_navigation.complete_pending(pending, result)
    elseif source_state.timeline_tab and vim.api.nvim_tabpage_is_valid(source_state.timeline_tab) then
      session_navigation.activate(result, {
        state = source_state, open_mode = "current", focus = session.selected_harness() == source_state,
      })
    end
    startup.mark("snapshot.apply.end")
    local initial_prompt = options and options.initial_prompt
    local opened_id = result and result.session and result.session.id
    if initial_prompt and opened_id and target_state.session and target_state.session.id == opened_id then
      local presentation = target_state.presentation
      local function submit(ready)
        if ready and target_state.presentation == presentation
          and target_state.session and target_state.session.id == opened_id
          and target_state.timeline_tab and vim.api.nvim_tabpage_is_valid(target_state.timeline_tab)
          and (not expected or session_navigation.same_workspace(target_state.session.workspace, expected))
          and M.submit_initial_prompt(target_state, initial_prompt, completed) then return end
        rejected("Could not submit the prompt in the requested worktree")
      end
      submit(true)
    elseif restore_draft or completed then
      rejected("Harness did not open the new session")
    end
  end)
end

---Keep unowned startup drafts out of session history and the input pipeline.
---@param state ForgeHarnessPresentationState
---@param command? string
---@return boolean
function M.admit_composer_input(state, command)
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
    if not M.reconnect(state, true) then
      notifications.error(state.execution_notice or host_error, "ForgeHarness")
    end
    return false
  end
  if not state.session or type(state.session.id) ~= "string" or state.session.id == "" then
    prompt_submission.report_uninitialized(state, "ForgeHarness")
    return false
  end
  return true
end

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
  composer_draft.set_text(composer, prompt.text, prompt.attachments, prompt.placement)
  if not M.admit_composer_input(state) or not prompt_submission.admit_execution(state) then
    if completed then completed("The resumed session cannot accept a prompt") end
    return true
  end
  prompt_submission.leave_composer_insert(state)
  prompt_history.record(prompt.text, state)
  prompt_submission.submit_composer(state, attachment.capture(composer), nil, completed)
  return true
end

return M
