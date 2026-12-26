local activity = require("forge.views.harness.activity")
local M = {}
local client = require("forge.client")
local rpc = require("forge.rpc")
local picker = require("forge.views.picker")
local notifications = require("forge.infra.notifications")

---@param active_elicitation table?
---@return string?
function M.key(active_elicitation)
  local elicitation = active_elicitation and active_elicitation.elicitation
  local question_set = elicitation and elicitation.question_set
  if not (active_elicitation and elicitation and question_set) then return nil end
  return table.concat({ active_elicitation.plan_id, question_set.id }, ":")
end

---@param state ForgeHarnessViewState
---@return boolean
function M.should_open(state)
  local key = M.key(state.active_elicitation)
  return not activity.busy(state) and key ~= nil and key ~= state.shown_question_key
end

function M.receive(state, incoming, replace)
  local current = state.active_elicitation
  if not incoming then return false end
  if not replace and M.key(current) ~= M.key(incoming) then return false end
  if current and current.plan_id == incoming.plan_id
    and current.elicitation.question_set.id == incoming.elicitation.question_set.id then
    local before, after = current.elicitation, incoming.elicitation
    if (after.answer_revision or 0) < (before.answer_revision or 0) then return false end
  end
  state.active_elicitation = incoming
  return true
end

---@param state ForgeHarnessViewState
function M.mark_opened(state)
  state.shown_question_key = M.key(state.active_elicitation)
end

---@param state ForgeHarnessViewState
function M.reset(state)
  state.shown_question_key = nil
end

---Report whether the editor holds an approval or question it can present.
---@param state table
---@return boolean
function M.has_pending_decision(state)
  -- The questions snapshot also keeps answered and withdrawn questions as history; only a pending
  -- one awaits the user.
  return #(state.approval or {}) > 0
    or require("forge.views.harness.questions").count(state) > 0
    or (state.active_elicitation ~= nil and state.active_elicitation.elicitation ~= nil)
end

---@param force? boolean
---@param state ForgeHarnessViewState
function M.open_plan_question(state, force, view)
  if not view.owns_focus(state) then return end
  local elicitation = state.active_elicitation and state.active_elicitation.elicitation
  if state.question_clarification or (activity.busy(state) and not force) or picker.is_open() or not elicitation then return end
  local plan_id = state.active_elicitation.plan_id
  local session_id = state.session.id
  local epoch, generation = state.runtime_epoch, client.host_get_generation()
  local question_target = { id = plan_id, set_id = elicitation.question_set.id }
  local draft = state.question_draft
  if draft and (draft.plan_id ~= plan_id or draft.question_set_id ~= elicitation.question_set.id
    or not vim.iter(elicitation.question_set.questions or {}):any(function(item) return item.id == draft.question_id end)) then
    state.question_draft = nil
    draft = nil
  end
  if not force and not M.should_open(state) then return end
  local host = view.picker_host(state)
  -- A view closed with `q` keeps its subscription but has no window to anchor the picker; the
  -- question stays unpresented until the view reopens.
  if #host.window_list == 0 then return end
  -- The picker opens in the current tab. A plan acceptance can publish its questions before
  -- the review's reply closes that tab and returns focus to Harness.
  if not force and not vim.tbl_contains(vim.api.nvim_tabpage_list_wins(0), host.control_win) then return end
  if not force and view.hold_while_typing(state, "plan_question", function()
    view.reconcile(state)
  end) then return end
  local function same_session()
    return state.session ~= nil and state.session.id == session_id and state.runtime_epoch == epoch
      and client.host_get_generation() == generation
  end
  local function current()
    local held = state.active_elicitation
    local shown = held and held.elicitation
    return same_session() and held and held.plan_id == plan_id and shown
      and shown.question_set.id == elicitation.question_set.id
  end
  ---Send one answer and adopt the question set that remains open after it.
  local function submit_answer(params, callback)
    if not current() then return end
    params.target = question_target
    rpc.active.question_answer(session_id, params, function(result, request_error, detail)
      if not same_session() or state.active_elicitation and not current() then return end
      if request_error then
        if state.execution_notice == "Submitting answers" then
          state.execution_notice = nil
          view.render(state)
        end
        notifications.error(request_error, "Harness question")
        callback(nil, request_error, detail)
        return
      end
      local remaining = result.active_elicitation
      M.receive(state, remaining, false)
      -- The reply that settles the last review question reports an acceptance the paused task
      -- only recorded; the review's decision reply stayed silent while these questions waited.
      if not remaining then
        if state.execution_notice == "Submitting answers" then state.execution_notice = nil end
        require("forge.views.harness.task").report_recorded_acceptance(state, nil)
      end
      callback(remaining and remaining.elicitation)
    end)
  end
  M.mark_opened(state)
  require("forge.views.harness.plan_question").open(elicitation, {
    state = state,
    current = current,
    focused = function() return view.owns_focus(state) end,
    picker_host = host,
    transcript_win = state.transcript_win,
    window_list = host.window_list,
    control_win = host.control_win,
    allow_ask = true,
    clarification_draft = draft,
    prompt_target = function(current)
      return {
        kind = "turn", session = state, workspace = state.session.workspace or vim.fn.getcwd(),
        is_current = function()
          local shown = state.active_elicitation and state.active_elicitation.elicitation
          return shown and shown.question_set.id == current.question_set.id
        end,
      }
    end,
    answer = submit_answer,
    ask = function(params)
      local authored = params.draft or { text = params.text, attachments = {} }
      require("forge.views.harness.prompt_history").record(authored, state)
      local pending_draft = { plan_id = plan_id, question_set_id = elicitation.question_set.id,
        question_id = params.question_id, option_label = params.option_label, text = params.text, authored = authored }
      state.question_draft = pending_draft
      state.question_clarification = pending_draft
      local text = require("forge.views.harness.question_options").clarification_text(authored.text, params.option_label)
      require("forge.views.harness.input_state").submit(state, { text = text, attachments = authored.attachments },
        nil, function(failure)
        if not failure and state.question_draft == pending_draft then state.question_draft = nil end
        M.reset(state)
        -- The clarification suppresses plan-question popups only until this read settles, whether
        -- it succeeds or not; a failed read must not disable the popups for the session's life.
        view.synchronize(function(_, sync_failure)
          if state.question_clarification ~= pending_draft then return end
          state.question_clarification = nil
          if not sync_failure then view.reconcile(state) end
        end, state)
      end, nil, nil, vim.tbl_extend("force", question_target, { owner = "plan_review", question_id = params.question_id }))
    end,
    pending = function()
      state.execution_notice = "Submitting answers"
      view.render(state)
    end,
    continue = function()
      state.execution_notice = nil
      rpc.active.question_continue(session_id, {
        operation_id = require("forge.command").identity(), target = question_target,
      }, function(_, request_error, error_detail)
        if not state.session or state.session.id ~= session_id or state.runtime_epoch ~= epoch
          or client.host_get_generation() ~= generation then return end
        if request_error and not (error_detail and error_detail.code == "turn_cancelled") then
          notifications.error(request_error, "Planning continuation")
        end
        view.render(state)
      end)
    end,
    closed = function()
      view.render(state)
    end,
  })
end

return M
