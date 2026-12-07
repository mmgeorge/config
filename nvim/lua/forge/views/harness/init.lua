local activity = require("forge.views.harness.activity")
local M = {}

local client = require("forge.client")
local provider_preference = require("forge.harness.provider_preference")
local config = require("forge.infra.config")
local controller = require("forge.views.harness.controller")
local layout = require("forge.views.harness.layout")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local session_navigation = require("forge.views.harness.session_navigation")
local picker = require("forge.views.picker")

local function valid_window(win) return win and vim.api.nvim_win_is_valid(win) end

---@class ForgeHarnessStartActivation
---@field open_mode? "current"|"tab"
---@field insert? boolean
---@field build_hidden? boolean Build a session other than the one `state` shows behind its panes
---  and swap it in once rendered, as a same-provider session switch does, so the view keeps the
---  session being left on screen instead of drawing a blank transcript.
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
    state = not activation.build_hidden and activation.open_mode ~= "tab" and state or nil,
    source_state = state,
    interaction_mode = "reconcile",
    open_mode = activation.open_mode,
    focus = session.selected_harness() == state
      and (activation.open_mode ~= "tab" or state.timeline_tab == vim.api.nvim_get_current_tabpage()),
    insert = activation.insert,
    on_settled = activation.on_settled,
  })
end

---@param conflict table
---@return ForgeChoicePopupOption[]
function M.lease_conflict_options(conflict)
  local option_list = {
    { key = "n", value = "new", label = "Start new session" },
    { key = "s", value = "select", label = "Select other session" },
    { key = "r", value = "retry", label = "Retry session" },
  }
  if conflict.native_fork == true then
    table.insert(option_list, 3, { key = "f", value = "fork", label = "Fork session" })
  end
  return option_list
end

local function finish_start(state, result, start_error, error_detail, callback)
  local startup = state.startup_trace
  local conflict = error_detail and error_detail.code == "session_lease_conflict" and error_detail.data or nil
  if conflict then
    if startup then startup.mark("lease_conflict") end
    local confirmed = false
    local option_list = M.lease_conflict_options(conflict)
    for _, option in ipairs(option_list) do option.detail = option.desc end
    picker.open({
      host = {
        window_list = { state.transcript_win, state.composer_win },
        control_win = state.composer_win,
      },
      page_list = {
        {
          id = "lease-conflict",
          title = "Session in Use",
          subtitle = "Another Neovim instance controls this Harness session.",
          column_headers = { "Action" },
          option_list = option_list,
        },
      },
      on_confirm = function(result)
        confirmed = true
        local action = result.option.value
        if action == "select" then
          picker.close(false, "user")
          local provider, workspace = config.options.harness.provider, vim.fn.getcwd()
          require("forge.views.harness.session_picker").open({
            window_list = { state.transcript_win, state.composer_win }, control_win = state.composer_win,
            transcript_win = state.transcript_win,
          }, {
            leased_id = conflict.session_id,
            native_fork = conflict.native_fork,
            disabled_reason = function(entry)
              if not session_navigation.same_workspace(entry.workspace, workspace) then
                return "Open Harness in the session's worktree to resume or fork it."
              end
              if entry.provider ~= provider then
                return "Startup recovery can only resume or fork sessions on " .. provider .. "."
              end
            end,
            on_select = function(entry, selection)
              selection.close()
              local activation = callback
              -- The first launch already has a new tab waiting for its initial session.
              if state.session then
                activation = vim.tbl_extend("force", callback or {}, {
                  open_mode = selection.open_mode, build_hidden = selection.open_mode == "current",
                })
              end
              local recovery_action = selection.action == "fork" and "fork" or "retry"
              client.session_resolve_lease_conflict(recovery_action, { session_id = entry.id },
                function(next_result, failure, detail) finish_start(state, next_result, failure, detail, activation) end)
            end,
            on_cancel = function() finish_start(state, nil, start_error, error_detail, callback) end,
          })
          return false
        end
        client.session_resolve_lease_conflict(action, conflict, function(next_result, next_error, next_detail)
          finish_start(state, next_result, next_error, next_detail, callback)
        end)
      end,
      on_close = function()
        if not confirmed then
          if startup then startup.finish("cancelled") end
          state.initial_snapshot_pending = nil
          controller.with_state(state, controller.render)
          if callback and callback.on_error then callback.on_error("Session selection cancelled") end
        end
      end,
    })
    return
  end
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
      controller.with_state(state, controller.render)
    end
    return
  end
  state.start_failure = nil
  if startup then startup.mark("snapshot.apply.begin") end
  apply_snapshot(state, result, callback)
  if startup then startup.mark("snapshot.apply.end") end
  if callback and callback.on_ready then callback.on_ready(result) end
end

---@param target_session_id? string Explicit destination when reopening the active session.
function M.open(target_session_id)
  local state = session.harness
  if valid_window(state.composer_win) then
    -- A view whose host stopped resumes its saved session in place.
    M.reconnect(state)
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
  controller.attach()
  controller.render()
  startup.mark("layout.ready")
  if target_session_id and state.host_error then
    state.initial_snapshot_pending = nil
    if M.reconnect(state) then
      startup.finish("reconnecting")
      vim.api.nvim_set_current_win(state.composer_win)
      return
    end
    state.initial_snapshot_pending = true
  end
  local transcript_buffer = assert(state.transcript_buf)
  client.session_initialize(function(result, start_error, error_detail)
    if state.transcript_buf ~= transcript_buffer or not vim.api.nvim_buf_is_valid(transcript_buffer)
      or not valid_window(state.composer_win) then startup.finish("closed_before_ready") return end
    finish_start(state, result, start_error, error_detail)
  end, target_session_id and { session_id = target_session_id } or nil, startup)
  vim.api.nvim_set_current_win(state.composer_win)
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
    M.open(session_id)
    if on_open then on_open(target) end
  else
    session_navigation.resume(session_id, on_open and { on_open = on_open } or nil)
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
function M.provider_switch_refusal()
  local state = session.harness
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
  if buffer and require("forge.views.harness.attachment").pending(buffer) then
    return "Cannot switch providers yet: this tab is still importing an attachment."
  end
  if buffer and vim.api.nvim_buf_is_valid(buffer)
    and vim.trim(table.concat(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), "\n")) ~= "" then
    return "Cannot switch providers yet: this tab has an unsent draft. Submit or clear it first."
  end
end

---@return boolean
function M.provider_switch_available()
  return M.provider_switch_refusal() == nil
end

---Resume this view's saved session after its host stops, keeping the composer draft unsent.
---@param state ForgeHarnessPresentationState
---@return boolean handled False when the view is not waiting for its host; true when the return
---  started, is already running, or was refused with its reason reported.
function M.reconnect(state)
  local saved = state.diagnostic and state.diagnostic.host_error
  if not (state.host_error and saved and saved.text == state.host_error and saved.recovery == "reconnect"
    and state.session and state.session.id) then
    return false
  end
  if state.switching_provider then return true end
  local session_id = state.session.id
  state.switching_provider, state.switch_notice = true, "Reconnecting Harness"
  controller.with_state(state, controller.render)
  local composer_insert = state.composer_win ~= nil and vim.api.nvim_get_current_win() == state.composer_win
    and vim.fn.mode(1):sub(1, 1) == "i"
  local function settle() state.switching_provider, state.switch_notice = false, nil end
  client.session_initialize(function(result, start_error, error_detail)
    finish_start(state, result, start_error, error_detail, {
      open_mode = "current",
      insert = composer_insert,
      on_settled = settle,
      on_ready = function()
        settle()
        controller.with_state(state, controller.render)
      end,
      on_error = function(reconnect_error)
        settle()
        notifications.error("Failed to reconnect Harness: " .. reconnect_error, "ForgeHarness")
        controller.with_state(state, controller.render)
      end,
    })
  end, { session_id = session_id })
  return true
end

---@class ForgeHarnessProviderDestination
---@field kind "new"|"resume"
---@field session_id? string
---@field open_mode? "current"|"tab" Place the destination in the current view by default.
---@field insert? boolean Restore the composer's mode from before its picker opened.
---@field on_settled? fun() Dismiss the picker once the destination replaces the source panes.
---@field persist_default? boolean Save `provider` as the default provider once the switch succeeds.
---  Defaults to true, for an explicit provider choice. A caller that only follows a chosen
---  session to its provider passes false, so resuming a session never changes the default.

---Open a destination with its own provider on the current host.
---@param provider string
---@param destination ForgeHarnessProviderDestination
---@return boolean started
function M.switch_provider(provider, destination)
  local state = session.harness
  if not destination or (destination.kind ~= "new" and destination.kind ~= "resume")
    or (destination.kind == "resume" and not destination.session_id) then
    notifications.error("Select a new chat or a session to resume", "Harness provider")
    return false
  end
  local provider_config = client.provider_map()[provider]
  if (not provider_config or provider_config.selectable == false) and destination.persist_default ~= false then
    notifications.error("Unknown Harness provider: " .. tostring(provider), "Harness provider")
    return false
  end
  local refusal = M.provider_switch_refusal()
  if refusal then
    notifications.warn(refusal, "Harness provider")
    return false
  end
  local source_id = state.session.id
  if provider == state.session.provider then return false end
  local provider_label = provider_config and provider_config.label or tostring(provider)
  local transcript_buffer = state.transcript_buf
  local open_mode = destination.open_mode or "current"
  local diagnostic = require("forge.views.harness.diagnostic")
  diagnostic.set(state, "switch_failure", nil)
  state.switching_provider, state.switch_notice = true, "Switching Harness to " .. provider_label
  controller.with_state(state, controller.render)

  local function settle()
    state.switching_provider, state.switch_notice = false, nil
    if destination.on_settled then destination.on_settled() end
  end

  local function complete(result, request_error)
    if request_error or not (result and result.session and result.session.id) then
      settle()
      local message = ("Switching to %s failed: %s"):format(
        provider_label, request_error or "Harness returned no destination session")
      diagnostic.set(state, "switch_failure", message,
        { category = "provider", severity = "error", recovery = "switch", clear_when = "next provider switch" })
      notifications.error(message, "Harness provider")
      controller.with_state(state, controller.render)
      return
    end
    if destination.persist_default ~= false then
      provider_preference.save(provider, function(saved, save_error)
        if saved then
          config.options.harness.provider = provider
        else
          notifications.error(save_error or "Failed to save provider preference", "Harness provider")
        end
      end)
    end
    if not state.session or state.session.id ~= source_id or state.transcript_buf ~= transcript_buffer
      or not valid_window(state.composer_win) then
      settle()
      return
    end
    local focus = session.selected_harness() == state and state.timeline_tab == vim.api.nvim_get_current_tabpage()
    local insert = destination.insert
    if insert == nil then
      insert = focus and vim.api.nvim_get_current_win() == state.composer_win
        and vim.api.nvim_get_mode().mode:sub(1, 1) == "i"
    end
    if open_mode == "tab" then
      settle()
      controller.with_state(state, controller.render)
    end
    session_navigation.activate(result, {
      source_state = state, open_mode = open_mode, focus = focus, insert = insert,
      on_settled = open_mode == "current" and settle or nil,
    })
  end

  if destination.kind == "new" then
    client.session_create({ source_session_id = source_id, provider = provider, name = "", wait_for_provider = true }, complete)
  else
    local session_id = destination.session_id
    client.request({ session_id = session_id, method = "session.resume",
      params = { session_id = session_id, wait_for_provider = true } }, complete)
  end
  return true
end

---@param name? string
---@param options? {open_mode?: "current"|"tab"}
function M.new_session(name, options)
  local source_state = session.harness
  local startup = require("forge.harness_startup_log").begin({ workspace = vim.fn.getcwd(), operation = "new" })
  local source_session_id = source_state.session and source_state.session.id or nil
  local replace_current = options and options.open_mode == "current"
    and source_state.timeline_tab and vim.api.nvim_tabpage_is_valid(source_state.timeline_tab)
    and valid_window(source_state.transcript_win) and valid_window(source_state.composer_win)
  local pending = not replace_current and session_navigation.begin_new(name, options and options.open_mode) or nil
  -- `/new` focuses its new tab's composer, whose entry leaves Insert mode. `/clear` keeps the
  -- focused composer, so it leaves Insert mode here, when submitted; the host's later reply keeps
  -- whatever mode the user has entered since.
  if replace_current and vim.api.nvim_get_current_win() == source_state.composer_win then vim.cmd("stopinsert") end
  startup.mark("layout.ready")
  startup.mark("session.new.dispatch")
  client.session_create({ source_session_id = source_session_id, name = name }, function(result, request_error)
    startup.mark("session.new.received", { session_id = result and result.session and result.session.id,
      success = request_error == nil })
    if request_error then
      startup.finish("failed")
      -- The host created no session, so the tab opened for it closes and the refusal is reported
      -- where the command was typed.
      if pending then session_navigation.fail_pending(pending, request_error, "ForgeHarness")
      else notifications.error(request_error, "ForgeHarness") end
      return
    end
    local target_state = pending and pending.state or source_state
    local target_buffer = target_state.transcript_buf
    if not target_buffer or not vim.api.nvim_buf_is_valid(target_buffer)
      or not target_state.timeline_tab or not vim.api.nvim_tabpage_is_valid(target_state.timeline_tab) then
      startup.finish("closed_before_ready")
      return
    end
    startup.mark("snapshot.apply.begin")
    if pending then
      session_navigation.complete_pending(pending, result)
    elseif source_state.timeline_tab and vim.api.nvim_tabpage_is_valid(source_state.timeline_tab) then
      session_navigation.activate(result, {
        state = source_state, open_mode = "current", focus = session.selected_harness() == source_state,
      })
    end
    startup.mark("snapshot.apply.end")
    startup.watch(target_state.transcript_buf)
  end)
end

return M
