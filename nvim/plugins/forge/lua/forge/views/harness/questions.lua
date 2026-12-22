local control_keys = require("forge.shared.keymaps").controls
local rpc = require("forge.rpc")
local M = {}

local picker = require("forge.views.picker")
local config = require("forge.infra.config")
local client = require("forge.client")

---@class ForgeQuestionView
---@field revision integer
---@field questions table[]

local active_state
local active_host
local active_tab
local build_spec

---@param state ForgeHarnessPresentationState
---@return integer, integer
function M.count(state)
  local pending, required = 0, 0
  for _, question in ipairs((state.questions or {}).questions or {}) do
    if question.resolution.kind == "pending" then
      pending = pending + 1
      if question.requirement == "required" then required = required + 1 end
    end
  end
  return pending, required
end

---True while the host's reply to the user's own answer is applied. A picker closed by that reply
---follows the user's decision, so the keys typed after it are not discarded.
local applying_answer_reply = false

---Refresh the owning question picker, closing completed answering sessions.
---@param state ForgeHarnessPresentationState
local function refresh_picker(state, question_id)
  if not picker.is_open("questions") or active_state ~= state then return end
  if M.count(state) == 0 and not state.question_show_history then
    picker.close(true, applying_answer_reply and "user" or nil)
  else
    local spec = build_spec(state, active_host)
    if question_id then
      for index, entry in ipairs(spec.page_list) do
        if entry.id == question_id then spec.initial_page = index break end
      end
    end
    picker.update(spec)
  end
end

---Apply the host's reply to the user's own answer, which may close the picker.
---@param state ForgeHarnessPresentationState
---@param result ForgeQuestionView
local function apply_answer_reply(state, result)
  applying_answer_reply = true
  local applied, failure = pcall(function()
    if not M.receive(state, result) then refresh_picker(state) end
  end)
  applying_answer_reply = false
  if not applied then error(failure, 0) end
end

local function submit(state, question, action, attachments)
  state.question_saving = state.question_saving or {}
  if state.question_saving[question.id] then return end
  local session_id = state.session.id
  local epoch, generation = state.runtime_epoch, client.host_get_generation()
  local operation = require("forge.command").identity()
  state.question_saving[question.id] = operation
  state.question_failure = nil
  local function receive(result, failure)
    if not state.session or state.session.id ~= session_id then return end
    if state.question_saving[question.id] ~= operation then return end
    state.question_saving[question.id] = nil
    if state.runtime_epoch ~= epoch or client.host_get_generation() ~= generation then return end
    if failure then
      state.question_failure = failure
      require("forge.infra.notifications").error(failure, "Harness question")
      refresh_picker(state)
    else
      apply_answer_reply(state, result)
    end
  end
  rpc.active.question_answer(session_id, {
    command = { operation_id = operation, question_id = question.id, revision = question.content.revision,
      action = action, attachments = attachments },
  }, receive)
end

---Answer every pending question with a composer message, as an **Other…** answer.
---
---A model that asked a question waits inside its question tool, and a steer cannot reach it
---until that tool returns. A prompt sent from the composer while the question waited therefore
---sat unread, so the composer's message answers the pending questions and returns the tool.
---@param state ForgeHarnessPresentationState
---@param text string
---@param attachments ForgeAttachmentSelection[]
---@param completed fun(failure?: string)
function M.answer_pending_from_composer(state, text, attachments, completed)
  local answers = {}
  for _, question in ipairs((state.questions or {}).questions or {}) do
    if question.resolution.kind == "pending" then
      answers[#answers + 1] = { question_id = question.id, revision = question.content.revision,
        action = { kind = "answer", answer = { kind = "other", text = text } },
        -- Attachments travel once, with the first answer.
        attachments = #answers == 0 and #attachments > 0 and attachments or nil }
    end
  end
  if #answers == 0 then return completed("No question is waiting for an answer") end
  -- The composer's message replaces any answers still drafted in the picker.
  state.question_answer_state = { answers = {} }
  local session_id = state.session.id
  if picker.is_open("questions") and active_state == state then picker.close(true, "user") end
  rpc.active.question_answer_batch(session_id, { operation_id = require("forge.command").identity(), answers = answers }, function(result, failure)
    if not state.session or state.session.id ~= session_id then return completed(failure) end
    if failure then
      require("forge.infra.notifications").error(failure, "Harness questions")
    else
      apply_answer_reply(state, result)
    end
    completed(failure)
  end)
end

---@class ForgeQuestionAnswerState
---@field answers table<string, {revision: integer, action: table, attachments?: string[]}>
---@field request? table
---@field saving? boolean
---@field failure? string

---Keep one session's unsent decisions separate from authoritative resolutions.
---@param state ForgeHarnessPresentationState
---@return ForgeQuestionAnswerState
local function answer_state(state)
  state.question_answer_state = state.question_answer_state or { answers = {} }
  return state.question_answer_state
end

---Submit exactly once when an explicit confirmation completes the pending set.
local function stage_answer(state, question, action, attachments)
  local drafts = answer_state(state)
  if drafts.saving then return end
  local entry = { revision = question.content.revision, action = action, attachments = attachments }
  if not vim.deep_equal(drafts.answers[question.id], entry) then drafts.request = nil end
  drafts.answers[question.id] = entry
  drafts.failure = nil
  local answers, pending = {}, {}
  for _, candidate in ipairs((state.questions or {}).questions or {}) do
    if candidate.resolution.kind == "pending" then
      pending[#pending + 1] = candidate
      local draft = drafts.answers[candidate.id]
      if draft and draft.revision == candidate.content.revision then
        answers[#answers + 1] = { question_id = candidate.id, revision = draft.revision,
          action = draft.action, attachments = draft.attachments }
      end
    end
  end
  if #answers ~= #pending then
    local current_index = 1
    for index, candidate in ipairs(pending) do if candidate.id == question.id then current_index = index break end end
    for offset = 1, #pending do
      local candidate = pending[(current_index + offset - 1) % #pending + 1]
      if not drafts.answers[candidate.id] then refresh_picker(state, candidate.id) return end
    end
    return
  end
  drafts.request = drafts.request or { operation_id = require("forge.command").identity(), answers = answers }
  local request = drafts.request
  local session_id = state.session.id
  local epoch, generation = state.runtime_epoch, client.host_get_generation()
  drafts.saving = true
  -- The last answer is the user's decision, so the picker closes with it and takes no further
  -- keys: those typed right after the submit key reach the window and mode it returns to. A
  -- failed save keeps the drafts, and reopening the questions shows the failure beside them.
  if picker.is_open("questions") and active_state == state then picker.close(true, "user") end
  rpc.active.question_answer_batch(session_id, request, function(result, failure)
    drafts.saving = false
    if failure then drafts.failure = failure end
    if not state.session or state.session.id ~= session_id or state.question_answer_state ~= drafts
      or state.runtime_epoch ~= epoch or client.host_get_generation() ~= generation then return end
    if failure then
      local reopen_key = require("forge.shared.keymap_setup").view_keys_for("harness", "reopen_question")[1]
      require("forge.infra.notifications").error(failure .. (reopen_key and (" · " .. reopen_key .. " reopen") or ""),
        "Harness questions")
      refresh_picker(state)
    else
      drafts.request = nil
      apply_answer_reply(state, result)
    end
  end)
end

local function page(state, question)
  local required = question.requirement == "required"
  local pending = question.resolution.kind == "pending"
  local content = question.content
  local session = state.session
  local prompt_target = {
    kind = "turn", session_id = session.id, turn_id = question.turn_id or question.exchange_id,
    workspace = session.workspace or vim.fn.getcwd(), session = state, question_id = question.id, revision = content.revision,
    is_current = function()
      if active_state ~= state then return false end
      for _, candidate in ipairs((state.questions or {}).questions or {}) do
        if candidate.id == question.id then
          return candidate.content.revision == content.revision and candidate.resolution.kind == question.resolution.kind
        end
      end
      return false
    end,
  }
  local drafts = answer_state(state)
  local draft = drafts.answers[question.id]
  local requirement = " · " .. (required and "Required" or "Optional")
  local options = {}
  if pending then
    for _, option in ipairs(content.options or {}) do
      options[#options + 1] = { id = option.id, label = option.label, detail = option.description, value = option.id,
        recommended = option.recommended }
    end
    options[#options + 1] = { id = "other", label = "Other…", detail = "Write in your own words.", input_kind = "other" }
  elseif question.resolution.kind == "answered" then
    options[#options + 1] = { id = "correct", label = "Correct answer…", detail = "Send a correction; preserve the earlier answer.", input_kind = "other" }
  end
  local details = { { text = content.question, group = "ForgePickerText" } }
  for _, message in ipairs(question.discussion or {}) do
    local label = ({ clarification = "You asked", reply = "Explanation", answer = "You answered", correction = "You corrected" })[message.kind]
    details[#details + 1] = { text = (label or message.kind) .. ": " .. message.text, group = "ForgePickerText" }
  end
  if draft then
    local label = "Ignored"
    if draft.action.kind == "answer" then
      local answer = draft.action.answer
      label = answer.text or answer.option_id
      for _, option in ipairs(content.options or {}) do if option.id == answer.option_id then label = option.label break end end
      if answer.feedback then label = label .. " — " .. answer.feedback end
    end
    details[#details + 1] = { text = "Draft answer: " .. label, group = "ForgePickerHint" }
  elseif pending then
    -- Text typed into "Other…" and not yet confirmed is still this question's answer in progress.
    local input = (state.question_drafts or {})[question.id] or {}
    local typed = vim.trim(input.prompt or "")
    if input.option_id == "other" and input.kind ~= "ask" and typed ~= "" then
      details[#details + 1] = { text = "Draft answer: Other… — " .. typed, group = "ForgePickerHint" }
    end
  end
  if drafts.failure then details[#details + 1] = { text = "Not saved: " .. drafts.failure, group = "ForgeHarnessToolFailure" } end
  if drafts.saving then details[#details + 1] = { text = "Saving answers…", group = "ForgePickerHint" } end
  if state.question_failure then details[#details + 1] = { text = "Not saved: " .. state.question_failure, group = "ForgeHarnessToolFailure" } end
  if (state.question_saving or {})[question.id] then details[#details + 1] = { text = "Saving…", group = "ForgePickerHint" } end
  return { id = question.id, title = content.header .. requirement,
    header_title = "Question · " .. content.header, header_title_suffix = requirement,
    confirm_description = pending and "Save draft and advance; submit all when every question is answered or ignored" or nil,
    content_list = details, option_list = require("forge.views.harness.question_presentation").ordered_options(options),
    wrap_column = 1, allow_input = true, question_input = pending and { allow_ask = true } or nil,
    input_height = config.options.picker.input_height, prompt_target = prompt_target,
    action_list = pending and not required and {
      { id = "dismiss", key = control_keys.dismiss_question, label = "ignore", desc = "Ignore optional question",
        callback = function() stage_answer(state, question, { kind = "dismiss" }) end },
    } or {},
  }
end

build_spec = function(state, host)
  local pages, by_id = {}, {}
  for _, question in ipairs((state.questions or {}).questions or {}) do
    if question.resolution.kind == "pending" or state.question_show_history then
      pages[#pages + 1] = page(state, question)
      by_id[question.id] = question
    end
  end
  local has_questions = #pages > 0
  if not has_questions then pages = { { id = "empty", title = "Questions", content_list = { { text = "No questions need answers.", group = "ForgePickerHint" } }, option_list = {} } } end
  return { owner = "questions", title = "Questions", host = vim.tbl_extend("force", host, { action_list = {} }), page_list = pages,
    page_navigation = "tabs", show_page_counter = has_questions, show_close_hint = true, wrap_pages = true, preserve_input = true,
    input_settle_ms = picker.focus_taking_settle_ms,
    keymaps = { close = { "<Esc>", "q" }, feedback = false, clear_input = false },
    resume_state = state.question_picker_resume,
    read_input_draft = function(id)
      local draft = (state.question_drafts or {})[id]
      if draft and (not draft.revision or draft.revision == by_id[id].content.revision) then
        return draft.authored or draft.prompt
      end
    end,
    save_input_draft = function(id, kind, draft, option)
      state.question_drafts = state.question_drafts or {}
      state.question_drafts[id] = { prompt = type(draft) == "table" and draft.text or draft,
        authored = type(draft) == "table" and draft or nil, kind = kind, option_id = option and option.id,
        revision = by_id[id].content.revision }
    end,
    action_list = { { id = "history", key = control_keys.history, desc = "Toggle question history", callback = function()
      state.question_show_history = not state.question_show_history
      refresh_picker(state)
    end } },
    on_confirm = function(result)
      local question = by_id[result.page.id]
      if not question or answer_state(state).saving then return false end
      result.text = result.text or ""
      local action
      if result.option.id == "correct" then action = { kind = "correct", text = result.text }
      elseif result.input_kind == "ask" then
        local label = result.option.value and result.option.label or nil
        local question_presentation = require("forge.views.harness.question_presentation")
        action = { kind = "clarify", text = question_presentation.clarification_text(result.text, label) }
      elseif result.option.id == "other" then action = { kind = "answer", answer = { kind = "other", text = result.text } }
      else action = { kind = "answer", answer = { kind = "selected", option_id = result.option.value, feedback = result.text ~= "" and result.text or nil } } end
      local attachments = result.draft and #result.draft.attachments > 0 and result.draft.attachments or nil
      if action.kind == "answer" then stage_answer(state, question, action, attachments)
      else submit(state, question, action, attachments) end
      return false
    end,
    on_close = function(resume) state.question_picker_resume = resume end,
  }
end

---@param state ForgeHarnessPresentationState
---@param host table
function M.open(state, host, question_id)
  if M.count(state) == 0 and not state.question_show_history then return end
  active_state, active_host = state, host
  active_tab = vim.api.nvim_get_current_tabpage()
  local spec = build_spec(state, host)
  if question_id then
    for index, entry in ipairs(spec.page_list) do
      if entry.id == question_id then spec.initial_page = index break end
    end
  end
  picker.open(spec)
end

---Release a question picker left in another tab, retaining its draft and selection.
function M.leave_tab()
  if not picker.is_open("questions") or active_tab == vim.api.nvim_get_current_tabpage() then return end
  active_state.questions_auto_pending = M.count(active_state) > 0
  picker.close()
end

---@class ForgeHistoricalQuestion
---@field question {id: string, header: string, question: string, options: {label: string, description: string, recommended: boolean}[]}
---@field status string
---@field discussion string[]

---Inspect the decision set captured by a saved transcript row.
---@param host table
---@param saved ForgeHistoricalQuestion[]
function M.open_saved(host, saved)
  local pages = {}
  for _, entry in ipairs(saved) do
    local question = entry.question
    local content = {
      { text = question.question, group = "ForgePickerText" },
      { text = entry.status, group = "ForgePickerHint" },
    }
    for _, option in ipairs(question.options) do
      local label = option.recommended and ("Recommended. " .. option.label) or option.label
      content[#content + 1] = { text = label .. ": " .. option.description, group = "ForgePickerText" }
    end
    for _, message in ipairs(entry.discussion) do
      content[#content + 1] = { text = message, group = "ForgePickerText" }
    end
    pages[#pages + 1] = {
      id = question.id,
      title = question.header,
      header_title = "Question · " .. question.header,
      content_list = content,
      read_only = true,
    }
  end
  if #pages == 0 then return end
  picker.open({
    owner = "historical_questions",
    title = "Questions",
    host = vim.tbl_extend("force", host, { action_list = {} }),
    page_list = pages,
    page_navigation = "tabs",
    show_page_counter = true,
    show_close_hint = true,
    wrap_pages = true,
    keymaps = { close = { "<Esc>", "q" } },
  })
end

---@param state ForgeHarnessPresentationState
---@param snapshot ForgeQuestionView
---@return boolean content_changed
function M.receive(state, snapshot)
  if not snapshot or snapshot == vim.NIL then return false end
  if state.questions and (state.questions.revision or 0) >= (snapshot.revision or 0) then return false end
  local content_changed = not state.questions or not vim.deep_equal(state.questions.questions, snapshot.questions)
  state.questions = snapshot
  local drafts = answer_state(state)
  local current = {}
  for _, question in ipairs(snapshot.questions or {}) do current[question.id] = question end
  for id, draft in pairs(drafts.answers) do
    local question = current[id]
    if not question or question.resolution.kind ~= "pending" or question.content.revision ~= draft.revision then
      drafts.answers[id] = nil
      drafts.request = nil
    end
  end
  if content_changed then refresh_picker(state) end
  return content_changed
end

return M
