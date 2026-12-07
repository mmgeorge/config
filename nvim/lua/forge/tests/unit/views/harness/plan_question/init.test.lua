-- Unit tests for `forge.views.harness.plan_question` (plan_question/init.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

---@param answered boolean
local function elicitation(answered)
  return {
    revision = 1, answer_revision = 0, current_index = answered and 1 or 0,
    answer = answered and { { question_id = "scope", response = { kind = "selected", option = "Small" } } } or {},
    question_set = { id = "set", questions = { { id = "scope", question = "Scope?", options = { { label = "Small" } } } } },
  }
end

---@param overrides table
local function host(overrides)
  local window = vim.api.nvim_get_current_win()
  return vim.tbl_extend("force", {
    window_list = { window }, control_win = window, allow_ask = true,
    answer = function() end, continue = function() end, closed = function() end, pending = function() end,
  }, overrides)
end

T["submit_reports_the_close"] = function()
  local plan_question = require("forge.views.harness.plan_question")
  local picker = require("forge.views.picker")
  local closed, continued = 0, 0
  plan_question.open(elicitation(true), host({
    closed = function() closed = closed + 1 end,
    continue = function() continued = continued + 1 end,
  }))
  local spec = picker._state_for_test().spec
  spec.on_confirm({ page = { id = "review" }, option = { value = "submit" } })
  assert(not picker.is_open(), "submitting answers left the picker open")
  eq(closed, 1)
  eq(continued, 1)
end

T["last_acceptance_answer_continues_once_after_a_successful_save"] = function()
  local plan_question = require("forge.views.harness.plan_question")
  local picker = require("forge.views.picker")
  local answered
  local closed, pending, continued = 0, 0, 0
  plan_question.open(elicitation(false), host({
    continue_on_last_answer = true,
    answer = function(_, callback) answered = callback end,
    closed = function() closed = closed + 1 end,
    pending = function() pending = pending + 1 end,
    continue = function() continued = continued + 1 end,
  }))
  local choice = { page = { id = "scope" }, option = { value = "Small", entry_kind = "choice" } }
  picker._state_for_test().spec.on_confirm(choice)
  eq({ picker.is_open(), closed, pending, continued }, { false, 1, 1, 0 })
  answered(nil, "Save failed")
  local question = picker._state_for_test().spec.page_list[1]
  eq({ question.id, question.content_list[1].text, continued }, { "scope", "Answer not saved: Save failed", 0 })
  picker._state_for_test().spec.on_confirm(choice)
  answered(elicitation(true))
  answered(elicitation(true))
  eq({ picker.is_open(), closed, pending, continued }, { false, 2, 2, 1 })
end

T["late_answer_leaves_other_pickers"] = function()
  local plan_question = require("forge.views.harness.plan_question")
  local picker = require("forge.views.picker")
  local answered
  local window = vim.api.nvim_get_current_win()
  plan_question.open(elicitation(false), host({ answer = function(_, callback) answered = callback end }))
  local spec = picker._state_for_test().spec
  eq(spec.page_list[1].column_headers, nil)
  for _, option in ipairs(spec.page_list[1].option_list) do eq(option.key, nil) end
  spec.on_confirm({ page = { id = "scope" }, option = { value = "Small", entry_kind = "choice" } })
  assert(answered, "the answer was not sent")
  picker.open({ owner = "approval", host = { window_list = { window }, control_win = window },
    page_list = { { id = "decision", option_list = { { label = "Allow once" } } } } })
  answered(elicitation(true))
  eq(picker._state_for_test().spec.owner, "approval")
  eq(picker._state_for_test().spec.page_list[1].id, "decision")
end

T["ask_about_a_choice_without_answering_then_confirm_with_instructions"] = function()
  local plan_question = require("forge.views.harness.plan_question")
  local picker = require("forge.views.picker")
  local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
  local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
  dofile("nvim/lua/forge/tests/support/stub.lua")(picker, "focus_taking_settle_ms", nil)
  local asked, answered
  local options = host({
    ask = function(request) asked = request end,
    answer = function(request) answered = request end,
  })
  local offered = elicitation(false)
  offered.question_set.questions[1].options = { { label = "Large" }, { label = "Small", description = "Limit the scope.", recommended = true } }
  plan_question.open(offered, options)
  local instance = picker._state_for_test()
  local choices = instance.spec.page_list[1].option_list
  eq({ choices[1].columns[1], choices[2].label, choices[3].label }, { "Recommended. Small", "Large", "Other…" })
  local first = instance.frame.primary_range[1].first
  eq(vim.trim(instance.frame.lines[first]), "Recommended. Small")
  eq(vim.trim(instance.frame.lines[first + 1]), "Limit the scope.")
  eq(vim.trim(instance.frame.lines[first + 2]), "Large")
  eq(vim.trim(instance.frame.lines[first + 3]), "Other…")
  eq(answered, nil)
  keymap.invoke("A", { buffer = instance.buf })
  eq(instance.input_kind, "ask")
  buffer.set(instance.input_buf, "How small?")
  keymap.invoke("<C-s>", { buffer = instance.input_buf })
  eq(asked, { question_id = "scope", option_label = "Small", text = "How small?" })
  eq(answered, nil)
  options.clarification_draft = asked
  plan_question.open(offered, options)
  instance = picker._state_for_test()
  eq(buffer.text(instance.input_buf), "How small?")
  keymap.invoke("C", { buffer = instance.buf })
  eq(instance.input_kind, "feedback")
  eq(buffer.text(instance.input_buf), "How small?")
  buffer.set(instance.input_buf, "Only change the picker.")
  keymap.invoke("<C-s>", { buffer = instance.input_buf })
  eq(answered.response, { kind = "selected", option = "Small", feedback = "Only change the picker." })
end

return T
