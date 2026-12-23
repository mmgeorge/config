local activity = require("forge.views.harness.activity")
local M = {}
local client = require("forge.client")
local rpc = require("forge.rpc")
local picker = require("forge.views.picker")
local notifications = require("forge.infra.notifications")

---Include the named option in a clarification. Freeform questions need no framing.
---@param text string
---@param option_label? string
---@return string
function M.clarification_text(text, option_label)
  if not option_label then return text end
  local option = "Option: " .. option_label
  if require("forge.shared.prompt").has_leading_skill(text) then return text .. "\n\n" .. option end
  return option .. "\n\n" .. text
end

---Put recommended choices first without changing the labels or values sent on submission.
---@param options table[] Fresh picker rows in question order.
---@return table[]
function M.ordered_options(options)
  local recommended, remaining = {}, {}
  for _, option in ipairs(options) do
    option.columns = { option.label }
    if option.detail and option.detail ~= "" then
      option.child_content_list = { { text = option.detail, group = "ForgePickerHint" } }
    end
    if option.recommended then
      local legacy_suffix = option.label:lower():find("%s*%(recommended%)$")
      local name = legacy_suffix and option.label:sub(1, legacy_suffix - 1) or option.label
      option.columns[1] = "Recommended. " .. name
      option.column_segments = { { { "Recommended.", "ForgePickerRecommended" } } }
      recommended[#recommended + 1] = option
    else
      remaining[#remaining + 1] = option
    end
  end
  return vim.list_extend(recommended, remaining)
end

---@param active_elicitation table?
---@return string?
function M.key(active_elicitation)
  local elicitation = active_elicitation and active_elicitation.elicitation
  local question_set = elicitation and elicitation.question_set
  if not (active_elicitation and elicitation and question_set) then return nil end
  local owner_id = active_elicitation.plan_id or active_elicitation.exchange_id or "unknown"
  local revision = elicitation.revision or question_set.id or 1
  return table.concat({ active_elicitation.owner or "unknown", owner_id, question_set.id, tostring(revision) }, ":")
end

---@param state ForgeHarnessPresentationState
---@return boolean
function M.should_present(state)
  local key = M.key(state.active_elicitation)
  return not activity.busy(state) and key ~= nil and key ~= state.presented_question_key
end

function M.receive(state, incoming, replace)
  local current = state.active_elicitation
  if not incoming or incoming == vim.NIL then return false end
  if not replace and M.key(current) ~= M.key(incoming) then return false end
  if current and current ~= vim.NIL and current.owner == incoming.owner
    and current.plan_id == incoming.plan_id and current.exchange_id == incoming.exchange_id
    and current.elicitation.question_set.id == incoming.elicitation.question_set.id then
    local before, after = current.elicitation, incoming.elicitation
    if (after.revision or 0) < (before.revision or 0) then return false end
    if after.revision == before.revision and (after.answer_revision or 0) < (before.answer_revision or 0) then return false end
  end
  state.active_elicitation = incoming
  return true
end

---@param state ForgeHarnessPresentationState
function M.mark_presented(state)
  state.presented_question_key = M.key(state.active_elicitation)
end

---@param state ForgeHarnessPresentationState
function M.reset(state)
  state.presented_question_key = nil
end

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

---@param force? boolean
---@param state ForgeHarnessPresentationState
function M.present_plan_question(state, force, view)
  if not view.owns_focus(state) then return end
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
  if not force and not M.should_present(state) then return end
  if picker.is_open() then return end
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
          view.render(state)
        end
        notifications.error(request_error, "Harness question")
        callback(nil, request_error, detail)
        return
      end
      state.active_plan = result.active_plan or state.active_plan
      local remaining = result.active_elicitation ~= vim.NIL and result.active_elicitation or nil
      M.receive(state, remaining, false)
      -- The reply that settles the last review question reports an acceptance the paused task
      -- only recorded; the review's decision reply stayed silent while these questions waited.
      if not remaining and accepting_plan then
        if state.execution_notice == "Submitting answers" then state.execution_notice = nil end
        require("forge.views.harness.task").report_recorded_acceptance(state, nil)
      end
      callback(remaining and remaining.elicitation)
    end)
  end
  M.mark_presented(state)
  state.plan_question_open = true
  require("forge.views.harness.plan_question").open(elicitation, {
    state = state,
    current = current,
    focused = function() return view.owns_focus(state) end,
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
      require("forge.views.harness.prompt_history").record(authored, state)
      local pending_draft = { owner_id = owner_id, question_set_id = elicitation.question_set.id,
        question_id = params.question_id, option_label = params.option_label, text = params.text, authored = authored }
      state.question_draft = pending_draft
      state.question_clarification = pending_draft
      require("forge.views.harness.input_state").submit(state, M.clarification_text(authored.text, params.option_label),
        authored.attachments, "auto", nil, function(failure)
        if not failure and state.question_draft == pending_draft then state.question_draft = nil end
        M.reset(state)
        -- The clarification suppresses plan-question popups only until this read settles, whether
        -- it succeeds or not; a failed read must not disable the popups for the session's life.
        view.synchronize(function(_, sync_failure)
          if state.question_clarification ~= pending_draft then return end
          state.question_clarification = nil
          if not sync_failure then view.reconcile(state) end
        end, state)
      end, nil, vim.tbl_extend("force", question_target, { question_id = params.question_id }))
    end,
    pending = function()
      state.execution_notice = "Submitting answers"
      view.render(state)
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
        view.render(state)
      end)
    end,
    closed = function()
      state.plan_question_open = false
      view.render(state)
    end,
  })
end

return M
