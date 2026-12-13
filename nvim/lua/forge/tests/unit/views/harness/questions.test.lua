-- Unit tests for `forge.views.harness.questions` (questions.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["saved_question_set_is_read_only_and_preserves_discussion"] = function()
  local questions = require("forge.views.harness.questions")
  local spec
  dofile("nvim/lua/forge/tests/support/stub.lua")(require("forge.views.picker"), "open", function(value)
    spec = value
  end)
  questions.open_saved({}, {
    {
      question = { id = "scope", header = "Scope", question = "Which paths?", options = {
        { label = "Changed", description = "Only changed paths", recommended = true },
      } },
      status = "Answered in a later exchange",
      discussion = { "You asked: Only tracked?", "Explanation: Include untracked.", "Automatic timeout: Changed" },
    },
    {
      question = { id = "notes", header = "Notes", question = "Other constraints?", options = {} },
      status = "Skipped on automatic timeout",
      discussion = {},
    },
  })
  eq(spec.owner, "historical_questions")
  eq(spec.page_list[1].id, "scope")
  eq(spec.page_list[2].id, "notes")
  eq(spec.page_list[1].read_only, true)
  eq(spec.page_list[2].read_only, true)
  eq(vim.tbl_map(function(line) return line.text end, spec.page_list[1].content_list), {
    "Which paths?",
    "Answered in a later exchange",
    "Recommended. Changed: Only changed paths",
    "You asked: Only tracked?",
    "Explanation: Include untracked.",
    "Automatic timeout: Changed",
  })
  eq(spec.on_confirm, nil)
end

local function question(id, requirement)
  return { id = id, requirement = requirement, content = { revision = 1, header = id, question = "Which layout?", options = {
    { id = "tabs", label = "Tabs", description = "Compact" }, { id = "sidebar", label = "Sidebar", description = "Wide" },
  } }, resolution = { kind = "pending" }, discussion = {} }
end

local function question_scene()
  vim.o.columns = 120
  vim.o.lines = 45
  require("forge").setup({ harness = { provider = "mock" } })
  local questions = require("forge.views.harness.questions")
  local picker = require("forge.views.picker")
  -- The case types into question pickers as soon as they open or close; the settle guard that
  -- discards those keys is covered by the picker's own cases.
  dofile("nvim/lua/forge/tests/support/stub.lua")(picker, "focus_taking_settle_ms", nil)
  local sent = mock_client.record()
  local state = { session = { id = "question-session" }, questions = { revision = 1, questions = { question("first", "required"), question("second", "optional") } } }
  local choices = state.questions.questions[1].content.options
  choices[1].recommended = true
  choices[1], choices[2] = choices[2], choices[1]
  local host = { window_list = { vim.api.nvim_get_current_win() }, control_win = vim.api.nvim_get_current_win() }
  local function select_answer(id)
    local current = picker._state_for_test()
    local state = require("forge.views.picker.state")
    local page = state.page(current.state, current.spec)
    local target
    for index, option in ipairs(page.option_list) do
      if option.id == id then target = index break end
    end
    local distance = assert(target, "missing answer: " .. id) - state.selected_index(current.state, current.spec)
    for _ = 1, math.abs(distance) do
      keymap.invoke(distance > 0 and "<Down>" or "<Up>", { buffer = current.buf })
    end
  end
  local function check_header(left, right)
    local instance = picker._state_for_test()
    local window = vim.api.nvim_win_get_config(instance.win)
    local chunks = window.title
    if left then eq(vim.trim(chunks[1][1]), left) end
    eq(vim.trim(chunks[#chunks][1]), right)
    local text = table.concat(vim.tbl_map(function(chunk) return chunk[1] end, chunks))
    eq(vim.fn.strdisplaywidth(text), window.width)
  end
  MiniTest.finally(function() pcall(picker.close) end)
  return {
    state = state, sent = sent, questions = questions, host = host, picker = picker,
    select_answer = select_answer, check_header = check_header, choices = choices,
  }
end

local function open_questions()
  local scene = question_scene()
  scene.questions.open(scene.state, scene.host)
  return scene
end

T["recommended_answer_renders_first_without_changing_the_original_choices"] = function()
  local scene = open_questions()
  local instance = scene.picker._state_for_test()
  eq(instance.spec.page_list[1].title, "first · Required")
  eq(instance.spec.page_list[1].column_headers, nil)
  eq(instance.spec.page_list[1].option_list[1].detail, "Compact")
  local badge = instance.frame.primary_range[1].spans[1]
  local line = instance.frame.lines[instance.frame.primary_range[1].first]
  eq(vim.trim(line), "Recommended. Tabs")
  local first = instance.frame.primary_range[1].first
  eq(vim.trim(instance.frame.lines[first + 1]), "Compact")
  eq(instance.frame.lines[first + 1]:find("Compact", 1, true), line:find("Recommended.", 1, true))
  eq(instance.frame.primary_range[2].first, first + 2)
  eq(vim.trim(instance.frame.lines[first + 2]), "Sidebar")
  eq(vim.trim(instance.frame.lines[first + 3]), "Wide")
  eq(line:sub(badge.first + 1, badge.last), "Recommended.")
  eq(badge.group, "ForgePickerRecommended")
  local style = vim.api.nvim_get_hl(0, { name = badge.group, link = false })
  eq(style.bold, true)
  eq(style.italic == true, false)
  eq(style.fg, tonumber(require("theme.palette").white:sub(2), 16))
  eq(scene.choices[1].id, "sidebar")
  eq(next(scene.state.question_answer_state.answers), nil)
end

T["question_titles_keep_the_requirement_and_count_when_truncated"] = function()
  local scene = open_questions()
  local instance = scene.picker._state_for_test()
  eq(#instance.spec.page_list[1].option_list, 3)
  for _, option in ipairs(instance.spec.page_list[1].option_list) do eq(option.key, nil) end
  for _, key in ipairs({ "n", "e", "o", "a" }) do eq(keymap.find(key, { buffer = instance.buf }), nil) end
  eq(instance.spec.page_list[1].content_list, { { text = "Which layout?", group = "ForgePickerText" } })
  eq(instance.spec.page_list[2].title, "second · Optional")
  eq(instance.spec.page_list[2].content_list, { { text = "Which layout?", group = "ForgePickerText" } })
  scene.check_header("Question · first · Required", "1/2")
  local short_title = instance.spec.page_list[1].header_title
  instance.spec.page_list[1].header_title = "Question · " .. string.rep("長", 120)
  scene.picker.update(instance.spec)
  scene.check_header(nil, "1/2")
  assert(vim.trim(vim.api.nvim_win_get_config(instance.win).title[1][1]):match("… · Required$"))
end

T["only_optional_questions_offer_ignore_in_help"] = function()
  local scene = open_questions()
  local instance = scene.picker._state_for_test()
  eq(scene.questions.count(scene.state), 2)
  assert(#instance.spec.page_list[1].action_list == 0, "required question can be dismissed")
  assert(not vim.inspect(vim.api.nvim_win_get_config(instance.win).footer):find("d ignore", 1, true),
    "required question showed an ignore shortcut")
  keymap.invoke("<Tab>", { buffer = scene.picker._state_for_test().buf })
  assert(scene.picker._state_for_test().state.page_index == 2, "Tab did not select the next question")
  scene.check_header("Question · second · Optional", "2/2")
  eq(vim.trim(vim.api.nvim_win_get_config(instance.win).footer[1][1]), "<Esc> close  ? help")
  local help_key = require("forge.shared.keymaps").view_keys_for("picker", "help", instance.spec.keymaps)[1]
  keymap.invoke(help_key, { buffer = scene.picker._state_for_test().buf })
  assert(buffer.text(0):find("Ignore optional question", 1, true),
    "optional question omitted ignore from help")
  assert(buffer.text(0):find("Save draft and advance", 1, true), "help omitted batched confirmation behavior")
  keymap.invoke("q")
end

T["cycling_question_tabs_restores_the_required_question_actions"] = function()
  local scene = open_questions()
  keymap.invoke("<Tab>", { buffer = scene.picker._state_for_test().buf })
  keymap.invoke("<Tab>", { buffer = scene.picker._state_for_test().buf })
  assert(scene.picker._state_for_test().state.page_index == 1, "Tab did not cycle question tabs")
  assert(not vim.inspect(vim.api.nvim_win_get_config(scene.picker._state_for_test().win).footer):find("d ignore", 1, true),
    "switching to required retained the optional ignore shortcut")
  keymap.invoke("<S-Tab>", { buffer = scene.picker._state_for_test().buf })
  assert(scene.picker._state_for_test().state.page_index == 2, "Shift-Tab did not select the previous question")
  keymap.invoke("<S-Tab>", { buffer = scene.picker._state_for_test().buf })
end

T["empty_clarification_returns_to_options_without_sending"] = function()
  local scene = open_questions()
  local instance = scene.picker._state_for_test()
  for _, exit in ipairs({ { "go", "" }, { "<Esc>", " \t" } }) do
    keymap.invoke("A", { buffer = instance.buf })
    eq(instance.frame.asking, true)
    buffer.set(instance.input_buf, exit[2])
    keymap.invoke(exit[1], { buffer = instance.input_buf })
    eq(vim.api.nvim_get_current_win(), instance.win)
    eq(instance.input_buf, nil)
    eq(instance.frame.asking, false)
    eq(#scene.sent, 0)
    eq(next(scene.state.question_answer_state.answers), nil)
  end
end

T["external_resolution_removes_only_the_answered_page"] = function()
  local scene = open_questions()
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  eq(#scene.sent, 0)
  eq(scene.state.question_answer_state.answers.first.action.answer.option_id, "tabs")
  assert(scene.questions.count(scene.state) == 2, "uncommitted answer changed pending count")
  local external = vim.deepcopy(scene.state.questions)
  external.revision = 2
  external.questions[1].resolution = { kind = "answered" }
  scene.questions.receive(scene.state, external)
  local instance = scene.picker._state_for_test()
  assert(#instance.spec.page_list == 1 and instance.spec.page_list[1].id == "second")
  assert(instance.spec.page_list[1].title == "second · Optional", "optional question lost its label")
  scene.check_header("Question · second · Optional", "1/1")
  eq(scene.questions.count(scene.state), 1)
end

T["incoming_question_preserves_the_selected_clarification_draft"] = function()
  local scene = open_questions()
  keymap.invoke("<Tab>", { buffer = scene.picker._state_for_test().buf })
  scene.select_answer("sidebar")
  keymap.invoke("A", { buffer = scene.picker._state_for_test().buf })
  local instance = scene.picker._state_for_test()
  assert(instance.input_buf and vim.api.nvim_buf_is_valid(instance.input_buf))
  buffer.set(instance.input_buf, { "Does this change existing sessions?" })
  local next_snapshot = vim.deepcopy(scene.state.questions)
  next_snapshot.revision = 3
  next_snapshot.questions[#next_snapshot.questions + 1] = question("third", "optional")
  scene.questions.receive(scene.state, next_snapshot)
  instance = scene.picker._state_for_test()
  eq(instance.spec.page_list[instance.state.page_index].id, "second")
  assert(vim.api.nvim_get_current_win() == instance.input_win, "incoming question stole input focus")
  assert(buffer.line(instance.input_buf, 1) == "Does this change existing sessions?", "incoming question discarded draft")
  scene.picker.close()
  local clarification_draft = { text = "Does this change existing sessions?", attachments = {} }
  eq(scene.state.question_picker_resume.draft_by_page.second, clarification_draft)
  scene.questions.open(scene.state, scene.host)
  instance = scene.picker._state_for_test()
  eq(instance.state.draft_by_page.second, clarification_draft)
end

T["older_publication_cannot_remove_pending_questions"] = function()
  local scene = open_questions()
  scene.questions.receive(scene.state, { revision = 2, questions = scene.state.questions.questions })
  scene.questions.receive(scene.state, { revision = 1, questions = {} })
  eq(scene.questions.count(scene.state), 2)
end

T["submitting_the_last_answer_restores_host_focus_before_the_reply"] = function()
  local scene = open_questions()
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  eq(scene.picker._state_for_test().spec.page_list[scene.picker._state_for_test().state.page_index].id, "second")
  local instance = scene.picker._state_for_test()
  local picker_window, picker_buffer = instance.win, instance.buf
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  assert(not scene.picker.is_open("questions"), "submitting the last answer left the picker taking keys")
  assert(not vim.api.nvim_win_is_valid(picker_window), "submitted question window survived")
  assert(not vim.api.nvim_buf_is_valid(picker_buffer), "submitted question buffer survived")
  assert(vim.api.nvim_get_current_win() == scene.host.control_win, "submission did not restore host focus")
end

T["failed_answer_reopens_with_a_notice_and_reuses_its_operation_id"] = function()
  local scene = open_questions()
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  local last_answer = scene.sent[#scene.sent]
  local notifications = require("forge.infra.notifications")
  local original_error = notifications.error
  local failure_notices = {}
  notifications.error = function(message) failure_notices[#failure_notices + 1] = message end
  local failed_operation = last_answer.spec.params.operation_id
  last_answer.callback(nil, "Answer could not be saved")
  notifications.error = original_error
  assert(not scene.picker.is_open("questions") and scene.questions.count(scene.state) == 2,
    "a failed final answer reopened the picker or resolved the question")
  eq(scene.state.question_answer_state.failure, "Answer could not be saved")
  assert(failure_notices[1] and failure_notices[1]:find("oe", 1, true), "the failure notice did not name the reopen key")
  scene.questions.open(scene.state, scene.host)
  local shown = vim.tbl_map(function(item) return item.text end, scene.picker._state_for_test().spec.page_list[1].content_list)
  assert(vim.tbl_contains(shown, "Not saved: Answer could not be saved"), "reopened questions hid the failure")
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  if scene.picker.is_open("questions") then keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf }) end
  last_answer = scene.sent[#scene.sent]
  eq(last_answer.spec.params.operation_id, failed_operation)
end

T["completed_answers_never_open_an_empty_picker"] = function()
  local scene = open_questions()
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  local last_answer = scene.sent[#scene.sent]
  local answered = vim.deepcopy(scene.state.questions)
  answered.revision = 6
  answered.questions[1].resolution = { kind = "answered" }
  answered.questions[2].resolution = { kind = "answered" }
  last_answer.callback(answered)
  assert(not scene.picker.is_open("questions"), "final saved answer left an empty picker open")
  scene.questions.open(scene.state, scene.host)
  assert(not scene.picker.is_open("questions"), "reopening completed answers created an empty picker")
end

T["idle_sessions_can_still_answer_retained_optional_questions"] = function()
  local scene = question_scene()
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(scene.state, false)
  scene.state.status = { kind = "idle" }
  scene.state.questions = { revision = 7, questions = { question("cancelled-work", "optional") } }
  scene.questions.open(scene.state, scene.host)
  assert(scene.picker.is_open("questions"), "idle cancellation hid an unanswered optional question")
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  local idle_answer = scene.sent[#scene.sent]
  eq(idle_answer.spec.params.answers[1].question_id, "cancelled-work")
  local idle_answered = vim.deepcopy(scene.state.questions)
  idle_answered.revision = 8
  idle_answered.questions[1].resolution = { kind = "answered" }
  idle_answer.callback(idle_answered)
  assert(not scene.picker.is_open("questions") and scene.questions.count(scene.state) == 0,
    "idle optional answer did not commit and close the picker")
end

T["withdrawal_closes_the_picker_but_explicit_history_stays_open"] = function()
  local scene = question_scene()
  local answered = vim.deepcopy(scene.state.questions)
  answered.revision = 6
  answered.questions[1].resolution = { kind = "answered" }
  answered.questions[2].resolution = { kind = "answered" }
  scene.state.questions = { revision = 7, questions = { question("withdrawn", "optional") } }
  scene.questions.open(scene.state, scene.host)
  scene.questions.receive(scene.state, { revision = 8, questions = {} })
  assert(not scene.picker.is_open("questions"), "withdrawing the final pending question left the picker open")
  scene.state.questions = answered
  scene.state.question_show_history = true
  scene.questions.open(scene.state, scene.host)
  scene.questions.receive(scene.state, { revision = 9, questions = answered.questions })
  assert(scene.picker.is_open("questions"), "history closed despite being explicitly requested")
  keymap.invoke("H", { buffer = scene.picker._state_for_test().buf })
  assert(not scene.picker.is_open("questions"), "leaving completed history displayed the empty page")
end

T["ignoring_the_final_optional_question_closes_the_picker"] = function()
  local scene = question_scene()
  scene.state.questions = { revision = 10, questions = { question("ignored", "optional") } }
  scene.questions.open(scene.state, scene.host)
  keymap.invoke("d", { buffer = scene.picker._state_for_test().buf })
  local ignored = scene.sent[#scene.sent]
  assert(ignored.spec.params.answers[1].action.kind == "dismiss", "ignore did not submit dismissal")
  local dismissed = vim.deepcopy(scene.state.questions)
  dismissed.revision = 11
  dismissed.questions[1].resolution = { kind = "dismissed" }
  ignored.callback(dismissed)
  assert(not scene.picker.is_open("questions"), "ignoring the final optional question left its picker open")
end

T["snapshot_refresh_preserves_insert_mode_cursor_and_the_answer_editor"] = function()
  local scene = question_scene()
  scene.state.questions = { revision = 12, questions = { question("editing", "optional") } }
  scene.questions.open(scene.state, scene.host)
  scene.select_answer("other")
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  local instance = scene.picker._state_for_test()
  local editing_buffer, editing_window = instance.input_buf, instance.input_win
  assert(editing_window and vim.api.nvim_win_is_valid(editing_window), "Other did not open the answer editor")
  local input_leaves = 0
  vim.api.nvim_create_autocmd("InsertLeave", { buffer = editing_buffer, callback = function()
    input_leaves = input_leaves + 1
  end })
  local verified_insert_refresh = false
  vim.keymap.set("i", "<F12>", function()
    assert(vim.api.nvim_get_mode().mode:sub(1, 1) == "i", "regression must run while inserting text")
    local cursor = vim.api.nvim_win_get_cursor(editing_window)
    local changedtick = vim.api.nvim_buf_get_changedtick(editing_buffer)
    local previous_leaves = input_leaves
    local original_update = scene.picker.update
    local updates = 0
    scene.picker.update = function(spec)
      updates = updates + 1
      return original_update(spec)
    end
    local ok, failure = pcall(function()
      for _ = 1, 20 do scene.questions.receive(scene.state, vim.deepcopy(scene.state.questions)) end
      assert(updates == 0, "unchanged session snapshots refreshed the question picker")
      local metadata_only = vim.deepcopy(scene.state.questions)
      metadata_only.revision = 13
      scene.questions.receive(scene.state, metadata_only)
      assert(scene.state.questions.revision == 13 and updates == 0, "revision-only update refreshed the question picker")
      local incoming = vim.deepcopy(scene.state.questions)
      incoming.revision = 14
      incoming.questions[#incoming.questions + 1] = question("arrived", "optional")
      scene.questions.receive(scene.state, incoming)
      assert(updates == 1, "a new question did not update the picker exactly once")
      local refreshed = scene.picker._state_for_test()
      assert(refreshed.input_buf == editing_buffer and refreshed.input_win == editing_window,
        "a new question recreated the answer editor")
      assert(vim.api.nvim_get_current_win() == editing_window and vim.api.nvim_get_mode().mode:sub(1, 1) == "i",
        "question refresh interrupted Insert mode")
      assert(vim.deep_equal(vim.api.nvim_win_get_cursor(editing_window), cursor), "question refresh moved the input cursor")
      assert(vim.api.nvim_buf_get_changedtick(editing_buffer) == changedtick, "question refresh rewrote the draft")
      assert(input_leaves == previous_leaves, "question refresh exited Insert mode")
    end)
    scene.picker.update = original_update
    assert(ok, failure)
    verified_insert_refresh = true
  end, { buffer = editing_buffer })
  keymap.feed("iabc<F12>def<Esc>")
  assert(verified_insert_refresh, "Insert-mode refresh regression did not execute")
  assert(buffer.line(editing_buffer, 1) == "abcdef",
    "typing across a question refresh lost or redirected characters: " .. vim.inspect(buffer.lines(editing_buffer)))
  local submit_other = keymap.get("<C-s>", { buffer = editing_buffer }).callback
  assert(submit_other, "retained answer editor lost its submit binding")
  submit_other()
  eq(scene.state.question_answer_state.answers.editing.action.answer.kind, "other")
  eq(scene.state.question_answer_state.answers.editing.action.answer.text, "abcdef")
  assert(not vim.api.nvim_win_is_valid(editing_window), "confirmed answer retained its obsolete editor")
  eq(scene.picker._state_for_test().spec.page_list[scene.picker._state_for_test().state.page_index].id, "arrived")
end

local function ask_about_sidebar()
  local scene = question_scene()
  scene.state.questions = { revision = 16, questions = { question("clarify-then-answer", "required") } }
  scene.questions.open(scene.state, scene.host)
  scene.select_answer("sidebar")
  keymap.invoke("A", { buffer = scene.picker._state_for_test().buf })
  return scene
end

T["clarification_sends_the_selected_option_and_preserves_the_draft_on_reply"] = function()
  local scene = ask_about_sidebar()
  local instance = scene.picker._state_for_test()
  eq(vim.api.nvim_get_current_win(), instance.input_win)
  eq(instance.frame.asking, true)
  eq(vim.wo[instance.input_win].statuscolumn:find("%#ForgePickerChosen#", 1, true) ~= nil, true)
  local clarification = "Show one example before I choose."
  buffer.set(instance.input_buf, { clarification })
  keymap.invoke("<C-s>", { buffer = scene.picker._state_for_test().input_buf })
  local clarification_request = scene.sent[#scene.sent]
  eq(clarification_request.spec.method, "session.active.question.answer")
  local clarification_command = clarification_request.spec.params.command
  eq(clarification_command.action, { kind = "clarify", text = "Option: Sidebar\n\n" .. clarification })
  eq(scene.state.question_answer_state.answers["clarify-then-answer"], nil)
  eq(clarification_command.question_id, "clarify-then-answer")
  eq(clarification_command.revision, 1)
  local explanation = vim.deepcopy(scene.state.questions)
  explanation.revision = 17
  explanation.questions[1].discussion = { { kind = "reply", text = "Tabs are compact; a sidebar is wide." } }
  clarification_request.callback(explanation)
  instance = scene.picker._state_for_test()
  assert(instance.input_kind == "ask" and instance.input_buf,
    "clarification response discarded the retained Ask editor")
  eq(buffer.line(instance.input_buf, 1), clarification)
end

T["changing_options_keeps_the_draft_as_a_clarification"] = function()
  local scene = ask_about_sidebar()
  local instance = scene.picker._state_for_test()
  local clarification = "Show one example before I choose."
  buffer.set(instance.input_buf, { clarification })
  local before_second_clarification = #scene.sent
  local editor = instance.input_buf
  local input_hints = vim.api.nvim_win_get_config(instance.win).footer[1][1]
  eq(input_hints:find("<Esc> options", 1, true) ~= nil, true)
  for _, key in ipairs({ "<C-c>", "<C-f>" }) do
    eq(keymap.find(key, { buffer = editor }), nil)
    eq(keymap.find(key, { buffer = instance.buf }), nil)
  end
  keymap.invoke("<Esc>", { buffer = editor })
  eq(vim.api.nvim_get_current_win(), instance.win)
  eq(instance.input_buf, editor)
  scene.select_answer("tabs")
  eq(instance.input_kind, "ask")
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  eq(scene.sent[#scene.sent].spec.params.command.action.text, "Option: Tabs\n\n" .. clarification)
  eq(#scene.sent, before_second_clarification + 1)
end

T["explicit_feedback_switch_converts_the_clarification_editor_to_an_answer"] = function()
  local scene = ask_about_sidebar()
  local instance = scene.picker._state_for_test()
  local clarification = "Show one example before I choose."
  buffer.set(instance.input_buf, { clarification })
  local editor = instance.input_buf
  keymap.invoke("<Esc>", { buffer = editor })
  scene.select_answer("tabs")
  local before_answer = #scene.sent
  keymap.invoke("C", { buffer = instance.buf })
  eq(instance.input_buf, editor)
  eq(buffer.text(editor), clarification)
  eq(instance.frame.asking, false)
  eq(vim.wo[instance.input_win].statuscolumn:find("%#ForgeHarnessPrompt#", 1, true) ~= nil, true)
  local instructions = "Use tabs only in this picker."
  buffer.set(editor, instructions)
  keymap.invoke("<Esc>", { buffer = editor })
  keymap.invoke("<CR>", { buffer = instance.buf })
  local selected_answer = scene.sent[#scene.sent]
  local selected_action = selected_answer.spec.params.answers[1].action
  assert(#scene.sent == before_answer + 1 and selected_action.kind == "answer",
    "confirming a selected answer resubmitted the Ask draft")
  assert(selected_action.answer.kind == "selected" and selected_action.answer.option_id == "tabs")
  eq(selected_action.answer.feedback, instructions)
  local resolved = vim.deepcopy(scene.state.questions)
  resolved.revision = 18
  resolved.questions[1].resolution = { kind = "answered" }
  selected_answer.callback(resolved)
  assert(not scene.picker.is_open("questions"), "selected answer did not resolve the question")
end

T["switching_between_feedback_and_ask_preserves_text_and_submits_the_chosen_action"] = function()
  local scene = question_scene()
  scene.state.questions = { revision = 19, questions = { question("answer-with-feedback", "required") } }
  scene.questions.open(scene.state, scene.host)
  keymap.invoke("C", { buffer = scene.picker._state_for_test().buf })
  local instance = scene.picker._state_for_test()
  assert(instance.input_kind == "feedback", "answer feedback used a clarification editor")
  eq(vim.api.nvim_get_current_win(), instance.input_win)
  eq(instance.frame.asking, false)
  buffer.set(instance.input_buf, { "Keep the compact layout." })
  keymap.invoke("<Esc>", { buffer = scene.picker._state_for_test().input_buf })
  scene.select_answer("other")
  keymap.invoke("A", { buffer = instance.buf })
  eq(buffer.text(instance.input_buf), "Keep the compact layout.")
  buffer.set(instance.input_buf, { "Could you suggest different options?" })
  keymap.invoke("<C-s>", { buffer = instance.input_buf })
  eq(scene.sent[#scene.sent].spec.params.command.action.text, "Could you suggest different options?")
  eq(scene.state.question_answer_state.answers["answer-with-feedback"], nil)
  scene.sent[#scene.sent].callback(scene.state.questions)
  keymap.invoke("<Esc>", { buffer = instance.input_buf })
  scene.select_answer("tabs")
  keymap.invoke("C", { buffer = instance.buf })
  eq(buffer.text(instance.input_buf), "Could you suggest different options?")
  buffer.set(instance.input_buf, "Keep the compact layout.")
  keymap.invoke("<C-s>", { buffer = instance.input_buf })
  local feedback_answer = scene.sent[#scene.sent].spec.params.answers[1].action
  assert(feedback_answer.kind == "answer" and feedback_answer.answer.option_id == "tabs")
  assert(feedback_answer.answer.feedback == "Keep the compact layout.",
    "confirming a structured answer discarded its explicit feedback")
end

T["answers_stay_editable_until_the_last_question"] = function()
  vim.o.columns, vim.o.lines = 120, 45
  local config = vim.deepcopy(require("forge.infra.config").options)
  config.harness.provider = "mock"
  require("forge").setup(config)
  local questions = require("forge.views.harness.questions")
  local picker = require("forge.views.picker")
  local requests = mock_client.record({ copy_params = true })
  local state = { session = { id = "batch-session" }, questions = { revision = 1, questions = {} } }
  for _, id in ipairs({ "first", "second" }) do
    state.questions.questions[#state.questions.questions + 1] = {
      id = id, requirement = "required", resolution = { kind = "pending" }, discussion = {},
      content = { revision = 1, header = id, question = "Which layout?", options = {
        { id = "tabs", label = "Tabs", description = "Compact" },
        { id = "sidebar", label = "Sidebar", description = "Wide" },
      } },
    }
  end
  local window = vim.api.nvim_get_current_win()
  questions.open(state, { window_list = { window }, control_win = window })
  keymap.invoke("<CR>", { buffer = picker._state_for_test().buf })
  eq(#requests, 0)
  eq(picker._state_for_test().state.page_index, 2)
  keymap.invoke("<S-Tab>", { buffer = picker._state_for_test().buf })
  eq(picker._state_for_test().spec.page_list[1].id, "first")
  picker._state_for_test().state.selected_index_by_page.first = 2
  keymap.invoke("<CR>", { buffer = picker._state_for_test().buf })
  eq(#requests, 0)
  keymap.invoke("<CR>", { buffer = picker._state_for_test().buf })
  eq(#requests, 1)
  eq(requests[1].spec.method, "session.active.question.answer_batch")
  eq(requests[1].spec.params.answers[1].action.answer.option_id, "sidebar")
  eq(requests[1].spec.params.answers[2].action.answer.option_id, "tabs")
end

-- An answer given while the turn that asked is still running must reach the host as an answer to
-- its question, never as a steering prompt; the host owns its delivery and labels it as a reply.
T["an_answer_during_a_running_turn_is_sent_as_an_answer"] = function()
  vim.o.columns, vim.o.lines = 120, 45
  local config = vim.deepcopy(require("forge.infra.config").options)
  config.harness.provider = "mock"
  require("forge").setup(config)
  local questions = require("forge.views.harness.questions")
  local picker = require("forge.views.picker")
  local requests = mock_client.record({ copy_params = true })
  local state = { session = { id = "running-session" }, activity = { revision = 1, phase = "running" },
    questions = { revision = 1, questions = { {
      id = "layout", requirement = "required", resolution = { kind = "pending" }, discussion = {},
      content = { revision = 1, header = "Layout", question = "Which layout?", options = {
        { id = "tabs", label = "Tabs", description = "Compact" },
      } },
    } } } }
  local window = vim.api.nvim_get_current_win()
  questions.open(state, { window_list = { window }, control_win = window })
  keymap.invoke("<CR>", { buffer = picker._state_for_test().buf })
  if #requests == 0 then keymap.invoke("<CR>", { buffer = picker._state_for_test().buf }) end
  eq(vim.tbl_map(function(request) return request.spec.method end, requests), { "session.active.question.answer_batch" })
  local answer = requests[1].spec.params.answers[1]
  eq({ answer.question_id, answer.action.answer.option_id }, { "layout", "tabs" })
end

-- The question picker closes once the host accepts the user's answer. That close follows the
-- user's own decision, so keys typed right after it belong to the composer; only a close the
-- user did not cause, such as an expiry, discards keys for the settle interval.
T["keys typed right after answering reach the window beneath"] = function()
  vim.o.columns, vim.o.lines = 120, 45
  local config = vim.deepcopy(require("forge.infra.config").options)
  config.harness.provider = "mock"
  require("forge").setup(config)
  local questions = require("forge.views.harness.questions")
  local picker = require("forge.views.picker")
  local function layout(kind)
    return { id = "layout", requirement = "required", resolution = { kind = kind }, discussion = {},
      content = { revision = 1, header = "Layout", question = "Which layout?", options = {
        { id = "tabs", label = "Tabs", description = "Compact" },
      } } }
  end
  mock_client.respond({ ["session.active.question.answer_batch"] = { revision = 2, questions = { layout("answered") } } })
  local state = { session = { id = "answering" }, questions = { revision = 1, questions = { layout("pending") } } }
  local window = vim.api.nvim_get_current_win()
  local composer = vim.api.nvim_get_current_buf()
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { "" })
  questions.open(state, { window_list = { window }, control_win = window })
  keymap.invoke("<CR>", { buffer = picker._state_for_test().buf })
  if picker.is_open() then keymap.invoke("<CR>", { buffer = picker._state_for_test().buf }) end
  eq(picker.is_open(), false)
  keymap.feed("ixy<Esc>")
  eq(vim.api.nvim_buf_get_lines(composer, 0, -1, false), { "xy" })
end

T["incoming_changes_invalidate_only_affected_drafts"] = function()
  local config = vim.deepcopy(require("forge.infra.config").options)
  config.harness.provider = "mock"
  require("forge").setup(config)
  local questions = require("forge.views.harness.questions")
  local picker = require("forge.views.picker")
  local requests = mock_client.record()
  local function question(id)
    return { id = id, requirement = "optional", discussion = {}, resolution = { kind = "pending" },
      content = { revision = 1, header = id, question = "Choose", options = { { id = "yes", label = "Yes" } } } }
  end
  local state = { session = { id = "changes" }, questions = { revision = 1, questions = { question("first"), question("second") } } }
  local window = vim.api.nvim_get_current_win()
  local host = { window_list = { window }, control_win = window }
  questions.open(state, host)
  keymap.invoke("<CR>", { buffer = picker._state_for_test().buf })
  eq(#requests, 0)
  picker.close()
  questions.open(state, host)
  eq(state.question_answer_state.answers.first.action.answer.option_id, "yes")
  local changed = vim.deepcopy(state.questions)
  changed.revision = 2
  changed.questions[#changed.questions + 1] = question("third")
  questions.receive(state, changed)
  eq(#requests, 0)
  assert(state.question_answer_state.answers.first)
  changed = vim.deepcopy(changed)
  changed.revision = 3
  changed.questions[1].content.revision = 2
  questions.receive(state, changed)
  eq(state.question_answer_state.answers.first, nil)
  eq(#requests, 0)
  keymap.invoke("d", { buffer = picker._state_for_test().buf })
  assert(state.question_answer_state.answers.second)
  changed = vim.deepcopy(changed)
  changed.revision = 4
  changed.questions[3].resolution = { kind = "withdrawn" }
  questions.receive(state, changed)
  eq(#requests, 0)
  assert(state.question_answer_state.answers.second)
  questions.open(state, host, "first")
  keymap.invoke("<CR>", { buffer = picker._state_for_test().buf })
  eq(#requests, 1)
  -- The submitted picker is closed, so no repeated Enter can send the batch twice.
  eq(picker.is_open("questions"), false)
  eq(requests[1].spec.params.answers[2].action.kind, "dismiss")
end

T["typed_other_answer_shows_as_its_draft"] = function()
  local config = vim.deepcopy(require("forge.infra.config").options)
  config.harness.provider = "mock"
  require("forge").setup(config)
  local questions = require("forge.views.harness.questions")
  local picker = require("forge.views.picker")
  mock_client.record({ copy_params = true })
  local state = { session = { id = "other-session" }, questions = { revision = 1, questions = { {
    id = "layout", requirement = "required", resolution = { kind = "pending" }, discussion = {},
    content = { revision = 1, header = "Layout", question = "Which layout?", options = {
      { id = "tabs", label = "Tabs", description = "Compact" },
    } },
  } } } }
  -- Text typed after choosing "Other…" and left unsubmitted is the question's draft answer.
  state.question_drafts = { layout = { kind = "other", option_id = "other", prompt = "A collapsible drawer" } }
  local window = vim.api.nvim_get_current_win()
  questions.open(state, { window_list = { window }, control_win = window })
  local content = vim.tbl_map(function(item) return item.text end, picker._state_for_test().spec.page_list[1].content_list)
  assert(vim.tbl_contains(content, "Draft answer: Other… — A collapsible drawer"),
    "the typed Other answer was not shown as a draft: " .. table.concat(content, " | "))
end

return T
