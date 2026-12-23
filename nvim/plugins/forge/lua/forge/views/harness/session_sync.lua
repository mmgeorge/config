local activity = require("forge.views.harness.activity")
local approval = require("forge.views.harness.approval")
local attachment = require("forge.shared.prompt.attachment")
local client = require("forge.client")
local composer_draft = require("forge.views.harness.composer")
local diagnostic = require("forge.views.harness.diagnostic")
local input_state = require("forge.views.harness.input_state")
local keymap_setup = require("forge.shared.keymap_setup")
local layout = require("forge.views.harness.layout")
local model_selection = require("forge.views.harness.model_selection")
local notifications = require("forge.infra.notifications")
local picker = require("forge.views.picker")
local picker_host = require("forge.views.harness.picker_host")
local prompt_history = require("forge.views.harness.prompt_history")
local question_presentation = require("forge.views.harness.question_presentation")
local queue_editor = require("forge.views.harness.queue_editor")
local recap = require("forge.views.harness.recap")
local rpc = require("forge.rpc")
local session = require("forge.session")
local session_open = require("forge.views.harness.session_open")
local snapshot = require("forge.views.harness.snapshot")
local turn_control = require("forge.views.harness.turn_control")
local winbar = require("forge.views.harness.winbar")

local M = {}

---Delays before the first, second, and third retry of a failed `session.active.state.get`. A read that
---still fails after the third retry leaves its failure visible until a later read succeeds.
local retry_delays_ms = { 1000, 2000, 4000 }

---Answer every caller waiting on a state read of `target`, exactly once.
---@param target table
---@param result? table
---@param failure? string
local function settle_state_sync(target, result, failure)
  local callbacks = target.state_sync_callback or {}
  target.state_sync_callback = nil
  for _, completed in ipairs(callbacks) do completed(result, failure) end
end

---Retry a failed state read of `target` after the next delay in `retry_delays_ms`.
---@param target table
---@param session_id string
local function schedule_state_sync_retry(target, session_id)
  local retry = target.state_sync_retry
  if not retry or retry.session_id ~= session_id then
    retry = { session_id = session_id, attempt = 0 }
    target.state_sync_retry = retry
  end
  retry.attempt = retry.attempt + 1
  local delay = retry_delays_ms[retry.attempt]
  if not delay then return end
  local attempt = retry.attempt
  vim.defer_fn(function()
    if target.state_sync_retry ~= retry or retry.attempt ~= attempt or target.host_error
      or not target.session or target.session.id ~= session_id then return end
    M.synchronize_state(nil, target)
  end, delay)
end

---Refresh canonical session state without interpreting command receipts as snapshots.
---@param callback? fun(result?: table, failure?: string)
---@param target_state? table
function M.synchronize_state(callback, target_state)
  local state = target_state or session.harness
  local session_id = state.session and state.session.id
  local generation = client.host_get_generation()
  local epoch = state.runtime_epoch
  if callback then
    state.state_sync_callback = state.state_sync_callback or {}
    table.insert(state.state_sync_callback, callback)
  end
  if state.host_error then
    settle_state_sync(state, nil, state.host_error)
    winbar.render(state)
    return
  end
  if not session_id then
    settle_state_sync(state, nil, "Harness session is unavailable")
    return
  end
  -- A session or owner replacement can issue its read while the previous read is outstanding.
  local pending = state.state_sync_pending
  if pending and pending.session_id == session_id and pending.host_generation == generation
    and pending.runtime_epoch == epoch then
    return
  end
  local observation = {
    session_id = session_id, host_generation = generation, runtime_epoch = epoch,
  }
  state.state_sync_pending = observation
  local invalidation = state.state_invalidation or 0
  rpc.active.state_get(session_id, {
    publication_cursor = state.publication_cursor,
  }, function(result, request_error, error_detail)
    if state.state_sync_pending ~= observation then return end
    state.state_sync_pending = nil
    if client.host_get_generation() ~= generation or not state.session
      or state.session.id ~= session_id then
      -- The view now shows another session or host, and no read was issued for it since. Read
      -- the current one so its reconciliation still runs and waiting callers are answered.
      if state.session and not state.host_error then
        vim.schedule(function() M.synchronize_state(nil, state) end)
      else
        settle_state_sync(state, nil, "Harness session changed before its state arrived")
      end
      return
    end
    if result and result.session and result.session.id ~= session_id then
      local failure = "Snapshot belongs to another conversation"
      diagnostic.set(state, "sync_error", failure,
        { owner = session_id, category = "protocol", severity = "error", recovery = "reconnect" })
      settle_state_sync(state, nil, failure)
      if session.harness == state then winbar.render(state) end
      return
    end
    if state.runtime_epoch ~= epoch
      and (not result or result.runtime_epoch ~= state.runtime_epoch) then
      vim.schedule(function() M.synchronize_state(nil, state) end)
      return
    end
    if result and result.session then snapshot.receive_publication(state, result) end
    if result and (invalidation ~= (state.state_invalidation or 0)
      or result.runtime_epoch == state.runtime_epoch
        and ((result.timeline_revision or 0) < (state.timeline_revision or 0)
          or (result.snapshot_revision or 0) < (state.snapshot_revision or 0))) then
      vim.schedule(function() M.synchronize_state(nil, state) end)
      return
    end
    if request_error or not result then
      local failure = request_error or "Harness returned an empty state snapshot"
      local code = error_detail and error_detail.code
      if code == "reconnect_invalid_cursor" then
        state.publication_cursor, state.publication_received, state.publication_more = nil, nil, nil
      end
      diagnostic.set(state, "sync_error", failure,
        { owner = session_id, category = "snapshot", recovery = "retry",
          severity = (not request_error or error_detail and code ~= "not_admitted" and code ~= "outcome_unknown") and "error" or "info" })
      if session.harness == state then winbar.render(state) end
      schedule_state_sync_retry(state, session_id)
      settle_state_sync(state, nil, failure)
      return
    end
    diagnostic.set(state, "sync_error", nil)
    state.state_sync_retry = nil
    snapshot.apply(state, result)
    if state.input and (state.input.runtime_epoch ~= state.runtime_epoch
      or state.input.host_generation ~= client.host_get_generation()) then input_state.refresh(state) end
    if result.live_publication then client.adopt_live_publication(result) end
    require("forge.views.harness.agent_picker").refresh()
    approval.reconcile(state, M.forget_held_popup)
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
    winbar.render(state)
    if result.owner_publication then
      if result.owner_publication.more then return end
    end
    settle_state_sync(state, result, nil)
  end)
end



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
    winbar.refresh(state)
    return
  end
  if event == "publication_confirmed" then
    if snapshot.confirm_publication(state, payload) and state.publication_more then
      vim.schedule(function() M.synchronize_state(nil, state) end)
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
    winbar.schedule_render(state)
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
      winbar.schedule_render(state)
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
    settle_state_sync(state, nil, payload.message)
    state.approval, state.active_wait, state.dismissed_approval_id, state.turn_status = {}, nil, nil, nil
    approval.reconcile(state, M.forget_held_popup)
    require("forge.views.harness.plan_question").close(state)
    if state.presentation and state.presentation.terminals then state.presentation.terminals.close() end
    winbar.refresh(state)
    return
  end
  if state.host_error then return end
  if event ~= "state_invalidated" then
    local route = require("forge.event_contract").route("session", event)
    if route == "ignore" then return end
    if route == "refresh" then M.synchronize_state(nil, state) return end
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
    if state.status.kind == "awaiting_input" and not question_presentation.holds_question(state) then M.synchronize_state(nil, state) end
    if state.active_elicitation then vim.schedule(function() M.reconcile_question_presentation(state) end) end
    winbar.schedule_render(state)
  elseif event == "provider_event" then
    if require("forge.event_contract").route("provider", payload.kind) == "ignore" then return end
    if payload.kind == "cleanup_progress" then
      local progress = payload.data or {}
      if progress.policy == "close" then
        diagnostic.set(state, "cleanup_notice", progress.message, {
          owner = progress.operation_id, category = "cleanup",
          severity = progress.state == "timed_out" and "warning" or "info",
        })
        winbar.schedule_render(state)
      end
    elseif payload.kind == "checks_configuration_error" then
      notifications.error((payload.data or {}).error or "Fix the project check configuration", "Harness checks")
    elseif payload.kind == "turn_started" then
      recap.clear(state)
      if state.turn_status then
        state.turn_status = nil
        winbar.schedule_render(state)
      end
      local scope = payload.data and payload.data.scope
      if scope and type(scope.exchange_id) == "string" and state.session then
        local inherited = state.pending_fork_rename
        state.pending_fork_rename = nil
        local name = state.session.name or ""
        if not state.rename_request and (name == "" or name == inherited) then
          require("forge.views.harness.session_name").rename(state, "", scope.exchange_id, function()
            winbar.render(state)
          end)
        end
      end
    elseif payload.kind == "turn_status" then
      state.turn_status = type(payload.text) == "string" and payload.text:gsub("%s+", " ") or nil
      winbar.schedule_render(state)
    elseif payload.kind == "prompt_submission" then
      winbar.schedule_render(state)
    elseif payload.kind == "approval_requested" then
      local request = payload.data or payload
      state.approval = state.approval or {}
      if not vim.iter(state.approval):any(function(approval) return approval.request_id == request.request_id end) then
        state.approval[#state.approval + 1] = request
      end
      winbar.refresh(state)
      vim.schedule(function() M.present_approval(false, state) end)
    elseif payload.kind == "approval_resolved" or payload.kind == "approval_cancelled" then
      local request = payload.data or payload
      approval.remove_pending(state, request.request_id)
      approval.reconcile(state, M.forget_held_popup)
      winbar.refresh(state)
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
      winbar.refresh(state)
      -- A resolved runtime has a live provider session, so its catalog can now name the model.
      -- A catalog failure leaves the id in the status line; the model picker reports such failures.
      provider_catalog.models(false, function(model_list)
        if model_list then winbar.refresh(state) end
      end)
    elseif payload.kind == "context_usage" then
      if state.session then state.session.context_usage = payload.data or payload end
      winbar.refresh(state)
    elseif payload.kind == "timeline_node_updated" then
      winbar.refresh(state)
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
    winbar.refresh(state)
    M.synchronize_state(nil, state)
  elseif event == "question" then
    if not question_presentation.receive(state, payload, true) then return end
    if state.plan_question_open and question_presentation.should_present(state) then
      require("forge.views.harness.plan_question").close(state)
      state.plan_question_open = false
    end
    vim.schedule(function() M.reconcile_question_presentation(state) end)
    winbar.schedule_render(state)
  elseif event == "question_updated" then
    if not question_presentation.receive(state, payload, false) then return end
    if question_presentation.should_present(state) then
      require("forge.views.harness.plan_question").close(state)
      state.plan_question_open = false
    end
    vim.schedule(function() M.reconcile_question_presentation(state) end)
    winbar.schedule_render(state)
  elseif event == "question_answered" then
    if state.plan_question_open then
      require("forge.views.harness.plan_question").close(state)
      state.plan_question_open = false
    end
    state.active_elicitation = nil
    question_presentation.reset(state)
    M.synchronize_state(nil, state)
  elseif event == "question_withdrawn" then
    state.active_elicitation = nil
    question_presentation.reset(state)
    M.synchronize_state(nil, state)
  elseif event == "plan_question" then
    state.active_plan = payload.plan or state.active_plan
    M.synchronize_state(nil, state)
  elseif event == "plan_question_updated" then
    state.active_plan = payload.plan or state.active_plan
    winbar.refresh(state)
    winbar.schedule_render(state)
  elseif event == "goal_changed" or event == "goal_continue_requested" then
    M.synchronize_state(nil, state)
  elseif event == "context_compacted" then
    if snapshot.apply(state, payload) then winbar.refresh(state) winbar.schedule_render(state) end
  elseif event == "session_configured" or event == "session_changed" then
    if snapshot.apply(state, payload.snapshot) then
      if state.input and state.input.runtime_epoch ~= state.runtime_epoch then input_state.refresh(state) end
      if state.model_catalog_bound and state.model_list_provisional then
        require("forge.views.harness.provider_catalog").models(false, function() end)
      end
      winbar.refresh(state)
      winbar.schedule_render(state)
    end
  elseif event == "agent_updated" then
    if require("forge.views.harness.agent_catalog").replace(state, payload) then
      require("forge.views.harness.agent_picker").refresh()
      winbar.schedule_render(state)
    end
  elseif event == "state_invalidated" then
    if payload.live_gap then input_state.refresh(state) end
    M.synchronize_state(nil, state)
  else
    error("Unhandled Harness session event: " .. tostring(event))
  end
end

---Identify the notice that announces a held popup, so it leaves when the popup opens or its
---request ends instead of at the notifier's timeout.
---@param state ForgeHarnessPresentationState
---@param kind string
---@return string
local function held_notice_id(state, kind)
  return ("forge-harness-held-%s-%s"):format(kind, tostring(state))
end

local function release_held_for(state)
  local held = state.held_popups
  if not held or #held == 0 then return end
  state.held_popups = nil
  for _, entry in ipairs(held) do notifications.withdraw(held_notice_id(state, entry.kind)) end
  return held[1].origin
end

---@param synchronized? boolean the state was just read, so a missing question is final
function M.reopen_question(synchronized, target_state)
  local state = target_state or session.harness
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
    require("forge.views.harness.questions").open(state, picker_host.for_session(state))
    return
  end
  if not (state.active_elicitation and state.active_elicitation.elicitation) then
    if not synchronized and state.status and state.status.kind == "awaiting_input" then
      -- The status says a question waits, but this editor never received it: read the host's.
      M.synchronize_state(function(_, failure)
        if failure then notifications.warn(failure, "ForgeHarness") return end
        if session.harness == state then M.reopen_question(true, state) end
      end, state)
      return
    end
    notifications.warn("No Harness approval or question awaits feedback", "ForgeHarness")
    return
  end
  M.present_plan_question(true, state)
end

---@param result table
---@param options? {present_questions?: boolean, on_execution_settled?: fun(ready: boolean, failure?: string)}
function M.activate_snapshot(result, options, target_state)
  local state = target_state or session.harness
  local previous_session = state.session and state.session.id
  local previous_epoch = state.runtime_epoch
  if not snapshot.apply(state, result) then
    state.initial_snapshot_pending = nil
    winbar.render(state)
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
  approval.reconcile(state, M.forget_held_popup)
  if previous_epoch ~= state.runtime_epoch or previous_session ~= state.session.id then
    require("forge.views.harness.plan_question").close(state)
  end
  winbar.render(state)
  -- A proven owner change in a retained view can leave uncertain offers to reconcile.
  if not prepared or previous_session == state.session.id and previous_epoch and previous_epoch ~= state.runtime_epoch then
    M.synchronize_state(nil, state)
  end
  if not options or options.present_questions ~= false then M.present_held_prompts(state) end
end

---Listen only to publications owned by the attached session.
---@param state ForgeHarnessPresentationState
local function subscribe(state)
  if state.unsubscribe then state.unsubscribe() end
  state.unsubscribe = client.session_events_subscribe(function(event, payload, event_session_id)
    if event_session_id and (not state.session or state.session.id ~= event_session_id) then return end
    local ok, failure = xpcall(function() on_event(state, event, payload) end, debug.traceback)
    if not ok then
      diagnostic.set(state, "sync_error", "Presentation failed: " .. tostring(failure),
        { owner = state.session and state.session.id or "presentation", category = "internal", severity = "error", recovery = "reconnect" })
      notifications.error(state.sync_error, "ForgeHarness")
      pcall(winbar.refresh, state)
    end
  end)
  if state.startup_publication then
    client.adopt_live_publication({ session = state.session, live_publication = state.startup_publication,
      timeline_revision = state.timeline_revision })
    state.startup_publication = nil
  end
end

local held_popup_order = { approval = 1, plan_question = 2, questions = 3 }
local held_popup_label = { approval = "Approval", plan_question = "Question", questions = "Question" }

---@return boolean typing Whether the editor is in a mode that takes typed text.
local function typing_mode()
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
local function release_held_popups()
  local state = session.harness
  if not owns_focus(state) or typing_mode() or picker.is_open() then return end
  local entry = table.remove(state.held_popups or {}, 1)
  if not entry then return end
  notifications.withdraw(held_notice_id(state, entry.kind))
  picker.present_from(entry.origin, entry.present)
  if state.held_popups and #state.held_popups > 0 then
    vim.schedule(function() picker.when_idle(release_held_popups) end)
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
  if not owns_focus(state) or not typing_mode() then return false end
  state.held_popups = state.held_popups or {}
  for _, entry in ipairs(state.held_popups) do
    if entry.kind == kind then entry.present = present return true end
  end
  local entry = { kind = kind, present = present,
    origin = { win = vim.api.nvim_get_current_win(), mode = vim.fn.mode(1) } }
  state.held_popups[#state.held_popups + 1] = entry
  table.sort(state.held_popups, function(left, right) return held_popup_order[left.kind] < held_popup_order[right.kind] end)
  local key = keymap_setup.view_keys_for("harness", "reopen_question")[1]
  notifications.info(held_popup_label[kind] .. " waiting" .. (key and (" · " .. key) or ""), "ForgeHarness",
    held_notice_id(state, entry.kind))
  return true
end

---Forget the `kind` popup held for `state` and withdraw its notice, because its request was
---resolved or cancelled while the user typed.
---@param state table
---@param kind "approval"|"plan_question"|"questions"
function M.forget_held_popup(state, kind)
  state.held_popups = vim.tbl_filter(function(entry)
    if entry.kind ~= kind then return true end
    notifications.withdraw(held_notice_id(state, entry.kind))
    return false
  end, state.held_popups or {})
end

function M.present_approval(reopen, target_state)
  approval.present(target_state or session.harness, reopen, {
    owns_focus = owns_focus, hold_while_typing = M.hold_while_typing, picker_host = picker_host.for_session,
    interrupt = turn_control.cancel_exchange, synchronize = M.synchronize_state,
    refresh = function(state)
      if session.harness == state then winbar.refresh() end
    end,
  })
end

function M.present_plan_question(force, target_state)
  question_presentation.present_plan_question(target_state or session.harness, force, {
    owns_focus = owns_focus, picker_host = picker_host.for_session, hold_while_typing = M.hold_while_typing,
    reconcile = M.reconcile_question_presentation, render = winbar.render, synchronize = M.synchronize_state,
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

---Open the question or approval the selected session's snapshot holds, once its view is on screen.
function M.present_held_prompts(target_state)
  local state = target_state or session.harness
  if not owns_focus(state) or typing_mode() then return end
  if not question_presentation.holds_question(state) then return end
  if picker.is_open() then
    picker.when_idle(function() M.present_held_prompts(state) end)
    return
  end
  release_held_popups()
  if picker.is_open() then return end
  M.present_approval(false, state)
  if picker.is_open() or state.approval_open then return end
  M.reconcile_question_presentation(state)
  local questions = require("forge.views.harness.questions")
  if not picker.is_open() and state.questions_auto_pending and questions.count(state) > 0 then
    state.questions_auto_pending = nil
    questions.open(state, picker_host.for_session(state))
  end
end

---Attach a live view to its input queue, mappings and host publications.
---@param state ForgeHarnessPresentationState Live view with mounted transcript and composer buffers.
---@param bind fun(state: ForgeHarnessPresentationState)
function M.attach(state, bind)
  local baseline = state.input_baseline
  state.input_baseline = nil
  local adopting_baseline = baseline ~= nil
  input_state.attach(state, function()
    if not adopting_baseline then winbar.schedule_render(state) end
    if queue_editor.delivered(state) then
      vim.schedule(function() M.settle_delivered_edit(state) end)
    end
  end, baseline)
  adopting_baseline = false
  local composer_buffer = state.composer_buf
  ---@cast composer_buffer integer
  bind(state)
  attachment.decorate(state.transcript_buf)
  local edit = state.queue_edit
  if edit and edit.buffer ~= composer_buffer then
    composer_draft.set_text(composer_buffer, edit.drafts[edit.entry] or edit.entry.text,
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
      queue_editor.remember(state, composer_draft.trimmed_text(composer_buffer))
      if event.event == "TextChanged" or event.event == "TextChangedI" then winbar.render_status_hint(state) end
    end,
  })
  if client.host_is_accepting() then state.host_error = nil end
  require("forge.views.harness.composer_interrupt").attach(composer_buffer,
    function() return session.harness == state and state.composer_buf == composer_buffer end,
    function(reserved) turn_control.cancel_turn(reserved) end, turn_control.reserve_stop, turn_control.withdraw_reserved_stop)
  if state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win) then
    require("forge.views.harness.workspace").attach(state)
  end
  prompt_history.attach(state.composer_buf)

  subscribe(state)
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

function M.finish_queue_edit(state, text, unqueue)
  local edit = state.queue_edit
  local selected = attachment.capture(state.composer_buf)
  local selected_placement = attachment.placement_for_text(selected, text)
  local previous = edit.entry
  local original, failure, attachments, recovered, placement = queue_editor.finish(state, text, unqueue, model_selection.model_command)
  if failure then
    if edit.entry ~= previous then
      local entry = edit.entry
      composer_draft.set_text(state.composer_buf, edit.drafts[entry], edit.attachments[entry],
        edit.placement and edit.placement[entry])
      winbar.refresh()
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
  composer_draft.set_text(state.composer_buf, original, attachments, placement)
  if state.composer_win and vim.api.nvim_win_is_valid(state.composer_win) then
    layout.resize_composer(state.composer_buf, state.composer_win)
    if unqueue then vim.api.nvim_set_current_win(state.composer_win) end
  end
  winbar.refresh()
  M.report_recovered_edit(recovered, saved_draft)
  if saved_draft and not recovered then
    notifications.info("Your earlier draft was saved to prompt history; press Up to recall it.", "ForgeHarness")
  end
  if state.presentation and not recovered then state.presentation.follow_tail() end
end

---Recover an edit after delivery won its reservation, keeping edits on other messages.
---@param state table
function M.settle_delivered_edit(state)
  if queue_editor.delivered(state) then M.finish_queue_edit(state, composer_draft.trimmed_text(state.composer_buf), false) end
end

return M
