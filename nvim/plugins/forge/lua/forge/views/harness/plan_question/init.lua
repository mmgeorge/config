local PlanQuestion = {}

local config = require("forge.infra.config")
local model = require("forge.views.harness.plan_question.model")
local picker = require("forge.views.picker")

local active_elicitation = nil
local active_host = nil
local active_tab = nil
---@class ForgePlanQuestionSubmission
---@field replica ForgeStateReplica
---@field revision integer
---@field by_question table<string, string>
---@field failed table<string, string>
---@field continue_requested? boolean
---@field continued? boolean

---@type ForgePlanQuestionSubmission?
local active_submission = nil

local function continue_if_ready(submission, host)
  if submission.continue_requested and not submission.continued
    and submission.replica.pending() == 0 and not next(submission.failed) then
    submission.continued = true
    host.continue()
  end
end

local function request_continuation(submission, host)
  -- A silent close skips the picker's on_close callback.
  picker.close(false, "user")
  if host.closed then host.closed() end
  submission.continue_requested = true
  if submission.replica.pending() == 0 then continue_if_ready(submission, host)
  elseif host.pending then host.pending() end
end

local function project_answer(elicitation, intent)
  elicitation.answer = vim.tbl_filter(function(answer) return answer.question_id ~= intent.question_id end, elicitation.answer or {})
  elicitation.answer[#elicitation.answer + 1] = { question_id = intent.question_id, response = vim.deepcopy(intent.response), source = "user" }
  elicitation.current_index = #(elicitation.question_set.questions or {})
  for index, question in ipairs(elicitation.question_set.questions or {}) do
    if not model.answer_for(elicitation, question.id) then elicitation.current_index = index - 1 break end
  end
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
  result = require("forge.views.harness.question_presentation").ordered_options(result)
  for index, option in ipairs(result) do
    if option == selected then return result, index end
  end
  return result, 1
end

local function question_page_list(elicitation, host)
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
    local operation = active_submission and active_submission.by_question[question.id]
    local failure = active_submission and operation and active_submission.failed[operation]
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

local function build_spec(elicitation, host)
  local submission = assert(active_submission, "question picker has no submission owner")
  local question = model.current_question(elicitation)
  local show_questions = question or host.continue_on_last_answer
  local function decide(choice)
    if not active_elicitation or active_submission ~= submission or host.current and not host.current() then return end
    if choice == "submit" and not next(submission.failed) then
      request_continuation(submission, host)
    else
      active_elicitation.current_index = 0
      picker.update(build_spec(active_elicitation, host))
    end
  end
  local pages = show_questions and question_page_list(elicitation, host) or { review_page(elicitation, decide) }
  local initial_page = show_questions and math.min((elicitation.current_index or 0) + 1, #pages) or 1
  if host.continue_on_last_answer then
    for index, page in ipairs(pages) do
      if submission.failed[submission.by_question[page.id]] then initial_page = index break end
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
      if not active_elicitation or active_submission ~= submission or host.current and not host.current() then return false end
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
      local response = entry_kind == "other"
          and { kind = "other", text = result.text }
        or {
          kind = "selected",
          option = result.option.value,
          feedback = result.text and result.text ~= "" and result.text or nil,
        }
      local identity = require("forge.command").identity()
      local previous = submission.by_question[question_id]
      if previous then
        submission.replica.remove(previous)
        submission.failed[previous] = nil
      end
      local attachments = result.draft and #result.draft.attachments > 0 and result.draft.attachments or nil
      local intent = { question_id = question_id, response = response, operation_id = identity, attachments = attachments }
      submission.by_question[question_id] = identity
      submission.replica.begin(identity, intent)
      active_elicitation = submission.replica.view()
      if host.continue_on_last_answer and not model.current_question(active_elicitation) and not next(submission.failed) then
        request_continuation(submission, host)
      else
        picker.update(build_spec(active_elicitation, host))
      end
      local completed = false
      host.answer(intent, function(next_elicitation, failure)
        if active_submission ~= submission or completed then return end
        completed = true
        if failure and submission.by_question[question_id] ~= identity then
          submission.replica.remove(identity)
          continue_if_ready(submission, host)
          return
        elseif failure then
          submission.failed[identity] = failure
          if submission.continue_requested then
            submission.continue_requested = false
            active_elicitation.current_index = 0
            if not picker.is_open() and (not host.focused or host.focused()) then
              picker.open(build_spec(active_elicitation, host))
            end
          elseif picker.is_open("plan_question") then
            picker.update(build_spec(active_elicitation, host))
          end
          return
        end
        submission.replica.remove(identity)
        if not next_elicitation then
          if picker.is_open("plan_question") then
            picker.close(false, "user")
            if host.closed then host.closed() end
          end
          return
        end
        submission.revision = math.max(submission.revision + 1, next_elicitation.answer_revision or 0)
        submission.replica.replace(next_elicitation, next_elicitation.answer_revision or submission.revision)
        active_elicitation = submission.replica.view()
        if submission.continue_requested then
          continue_if_ready(submission, host)
        elseif picker.is_open("plan_question") then picker.update(build_spec(active_elicitation, host)) end
      end)
      return false
    end,
    on_close = host.closed,
  }
end

---@param elicitation table
---@param host table
function PlanQuestion.open(elicitation, host)
  active_elicitation = vim.deepcopy(elicitation)
  active_host = host
  active_tab = vim.api.nvim_get_current_tabpage()
  active_submission = { replica = require("forge.replica").new(elicitation, elicitation.answer_revision or 0, project_answer),
    revision = elicitation.answer_revision or 0, by_question = {}, failed = {} }
  picker.open(build_spec(active_elicitation, active_host))
end

function PlanQuestion.is_open()
  return picker.is_open("plan_question")
end

function PlanQuestion.close(state)
  if not picker.is_open("plan_question") or not active_host or (state and active_host.state ~= state) then return end
  picker.close()
end

---Release a question picker left in another tab.
function PlanQuestion.leave_tab()
  if active_tab == vim.api.nvim_get_current_tabpage() or not PlanQuestion.is_open() then return end
  if active_host and active_host.state then active_host.state.presented_question_key = nil end
  PlanQuestion.close()
end

function PlanQuestion._state_for_test()
  return picker._state_for_test()
end

return PlanQuestion
