local PlanQuestion = {}

local config = require("forge.infra.config")
local model = require("forge.views.harness.plan_question.model")
local picker = require("forge.views.picker")

---@class ForgePlanQuestionSubmission
---@field host table Callbacks for the session that opened the picker.
---@field tab integer
---@field confirmed table Last accepted question state from the host.
---@field pending table<string, {response: ForgeActivePlanAnswer, failure?: string}> Unconfirmed answers keyed by question.
---@field continue_requested? boolean
---@field continued? boolean

---@type ForgePlanQuestionSubmission?
local active_submission = nil

local function has_failed_answer(submission)
  for _, answer in pairs(submission.pending) do
    if answer.failure then return true end
  end
  return false
end

local function continue_if_ready(submission)
  if submission.continue_requested and not submission.continued
    and not next(submission.pending) then
    submission.continued = true
    submission.host.continue()
  end
end

local function request_continuation(submission)
  local host = submission.host
  -- A silent close skips the picker's on_close callback.
  picker.close(false, "user")
  if host.closed then host.closed() end
  submission.continue_requested = true
  if not next(submission.pending) then continue_if_ready(submission)
  elseif host.pending then host.pending() end
end

local function displayed_questions(submission, start_index)
  local elicitation = vim.deepcopy(submission.confirmed)
  if next(submission.pending) then
    elicitation.answer = vim.tbl_filter(function(answer) return not submission.pending[answer.question_id] end, elicitation.answer or {})
    local questions = elicitation.question_set.questions or {}
    elicitation.current_index = #questions
    for index, question in ipairs(questions) do
      local pending = submission.pending[question.id]
      if pending then
        elicitation.answer[#elicitation.answer + 1] = {
          question_id = question.id, response = vim.deepcopy(pending.response), source = "user",
        }
      elseif elicitation.current_index == #questions and not model.answer_for(elicitation, question.id) then
        elicitation.current_index = index - 1
      end
    end
  end
  if start_index then elicitation.current_index = start_index end
  return elicitation
end

local function option_list(question, elicitation)
  local entries = model.entries(question)
  local answer = model.answer_for(elicitation, question.id)
  local selected_index = model.selected_entry_index(entries, answer)
  local result = {}
  for _, entry in ipairs(entries) do
    result[#result + 1] = {
      id = entry.option and ("choice:" .. entry.option) or "other",
      label = entry.label,
      detail = entry.description,
      value = entry.option,
      entry_kind = entry.kind,
      input_kind = entry.kind == "other" and "other" or nil,
      answer_draft = model.input_text(entry, answer),
      recommended = entry.recommended,
    }
  end
  local selected = answer and result[selected_index]
  result = require("forge.views.harness.question_options").ordered_options(result)
  for index, option in ipairs(result) do
    if option == selected then return result, index end
  end
  return result, 1
end

local function question_page_list(submission, elicitation, host)
  local question_set = elicitation.question_set or {}
  local page_list = {}
  for index, question in ipairs(question_set.questions or {}) do
    local options, selected_index = option_list(question, elicitation)
    local draft = host.clarification_draft
    if draft and draft.question_id == question.id then
      for entry_index, option in ipairs(options) do
        if option.value == draft.option_label then
          selected_index = entry_index
          option.ask_draft = draft.authored or draft.text
          break
        end
      end
    end
    local pending = submission.pending[question.id]
    local failure = pending and pending.failure
    page_list[#page_list + 1] = {
      id = question.id,
      title = question.header or question.question or "Answer Question",
      subtitle = question.question ~= question.header and question.question or question.detail,
      wrap_column = 1,
      option_list = options,
      selected_index = selected_index,
      question_input = { allow_ask = host.allow_ask ~= false and host.ask ~= nil },
      allow_input = true,
      prompt_target = host.prompt_target and host.prompt_target(elicitation, question),
      input_height = config.options.picker.input_height,
      content_list = failure and { { text = "Answer not saved: " .. failure, group = "DiagnosticError" } } or nil,
    }
  end
  return page_list
end

local function review_page(elicitation, decide)
  local content_list = {}
  for index, item in ipairs(model.review_item_list(elicitation)) do
    content_list[#content_list + 1] = {
      text = ("%d. %s"):format(index, item.question),
      group = "ForgePickerQuestion",
    }
    content_list[#content_list + 1] = { text = item.answer, group = "ForgePickerAnswer" }
    if item.additional_input then
      content_list[#content_list + 1] = { text = item.additional_input, group = "ForgePickerText" }
    end
  end
  local actions = require("forge.infra.confirm").actions(function() decide("submit") end,
    function() decide("revise") end, { yes_label = "Submit answers", no_label = "Revise answers" })
  return {
    id = "review",
    title = ("Review Answers (%d)"):format(model.question_count(elicitation)),
    content_list = content_list,
    option_list = {
      { label = actions[1].label, value = "submit" },
      { label = actions[2].label, value = "revise" },
    },
    action_list = actions,
    column_headers = { "Action" },
  }
end

local function build_spec(submission, elicitation)
  local host = submission.host
  local question = model.current_question(elicitation)
  local show_questions = question or host.continue_on_last_answer
  local function decide(choice)
    if active_submission ~= submission or host.current and not host.current() then return end
    if choice == "submit" and not has_failed_answer(submission) then
      request_continuation(submission)
    else
      picker.update(build_spec(submission, displayed_questions(submission, 0)))
    end
  end
  local pages = show_questions and question_page_list(submission, elicitation, host) or { review_page(elicitation, decide) }
  local initial_page = show_questions and math.min((elicitation.current_index or 0) + 1, #pages) or 1
  if host.continue_on_last_answer then
    for index, page in ipairs(pages) do
      local pending = submission.pending[page.id]
      if pending and pending.failure then initial_page = index break end
    end
  end
  if host.clarification_draft then
    for index, page in ipairs(pages) do
      if page.id == host.clarification_draft.question_id then initial_page = index break end
    end
  end
  return {
    owner = "plan_question",
    deadline = elicitation.deadline,
    input_settle_ms = picker.focus_taking_settle_ms,
    host = host.picker_host and vim.tbl_extend("force", host.picker_host, { action_list = {} }) or {
      window_list = host.window_list or { host.transcript_win },
      control_win = host.control_win or host.transcript_win,
    },
    page_list = pages,
    show_close_hint = true, keymaps = { feedback = false, clear_input = false, close = { "<Esc>", "q" } },
    initial_page = initial_page,
    initial_input_kind = host.clarification_draft and "ask" or nil,
    on_confirm = function(result)
      if active_submission ~= submission or host.current and not host.current() then return false end
      if result.page.id == "review" then
        decide(result.option.value)
        return false
      end
      local question_id = result.page.id
      local entry_kind = result.option.entry_kind
      if result.input_kind == "ask" then
        picker.close(false, "user")
        host.ask({ question_id = question_id, option_label = result.option.value, text = result.text, draft = result.draft })
        return false
      end
      ---@type ForgeActivePlanAnswer
      local response = entry_kind == "other"
          and { kind = "other", text = result.text }
        or {
          kind = "selected",
          option = result.option.value,
          feedback = result.text and result.text ~= "" and result.text or nil,
        }
      local identity = require("forge.command").identity()
      ---@type {response: ForgeActivePlanAnswer, failure?: string}
      local pending = { response = response }
      submission.pending[question_id] = pending
      local shown = displayed_questions(submission)
      if host.continue_on_last_answer and not model.current_question(shown) and not has_failed_answer(submission) then
        request_continuation(submission)
      else
        picker.update(build_spec(submission, shown))
      end
      local replied = false
      local attachments = result.draft and #result.draft.attachments > 0 and result.draft.attachments or nil
      host.answer({ question_id = question_id, response = response,
        operation_id = identity, attachments = attachments }, function(next_elicitation, failure)
        if active_submission ~= submission or replied then return end
        replied = true
        local still_pending = submission.pending[question_id] == pending
        if failure then
          if not still_pending then
            continue_if_ready(submission)
            return
          end
          pending.failure = failure
          if submission.continue_requested then
            submission.continue_requested = false
            if not picker.is_open() and (not host.focused or host.focused()) then
              picker.open(build_spec(submission, displayed_questions(submission, 0)))
            end
          elseif picker.is_open("plan_question") then
            picker.update(build_spec(submission, displayed_questions(submission)))
          end
          return
        end
        if still_pending then submission.pending[question_id] = nil end
        if not next_elicitation then
          if picker.is_open("plan_question") then
            picker.close(false, "user")
            if host.closed then host.closed() end
          end
          return
        end
        if (next_elicitation.answer_revision or 0) >= (submission.confirmed.answer_revision or 0) then
          submission.confirmed = vim.deepcopy(next_elicitation)
        end
        if submission.continue_requested then
          continue_if_ready(submission)
        elseif picker.is_open("plan_question") then
          picker.update(build_spec(submission, displayed_questions(submission)))
        end
      end)
      return false
    end,
    on_close = host.closed,
  }
end

---@param elicitation table
---@param host table
function PlanQuestion.open(elicitation, host)
  ---@type ForgePlanQuestionSubmission
  local submission = { host = host, tab = vim.api.nvim_get_current_tabpage(), confirmed = vim.deepcopy(elicitation), pending = {} }
  active_submission = submission
  picker.open(build_spec(submission, displayed_questions(submission)))
end

function PlanQuestion.close(state)
  local host = active_submission and active_submission.host
  if not host or not picker.is_open("plan_question") or (state and host.state ~= state) then return end
  picker.close()
end

---Release a question picker left in another tab.
function PlanQuestion.leave_tab()
  local submission = active_submission
  if not submission or submission.tab == vim.api.nvim_get_current_tabpage() or not picker.is_open("plan_question") then return end
  if submission.host.state then submission.host.state.shown_question_key = nil end
  PlanQuestion.close()
end

return PlanQuestion
