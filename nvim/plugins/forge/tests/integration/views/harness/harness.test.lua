local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local deferred = dofile("nvim/plugins/forge/tests/support/deferred.lua")
local activity = dofile("nvim/plugins/forge/tests/support/activity.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks({
  pre_case = function()
    -- Keep local configuration outside the view fixture.
    local rpc = require("forge.rpc")
    rpc.harper_settings = function(_, reply) reply({}) end
    rpc.repository_preferences = function(_, reply) reply({}) end
    require("forge.views.harness")
  end,
}) })

T["a second saved session view has resolvable transcript and composer URIs"] = function()
  local layout = require("forge.views.harness.layout")
  local key = "harness:saved:sample:1234567890"
  local transcript = layout.create_transcript_buffer(key)
  local composer = layout.create_composer_buffer(key)
  eq(vim.uri_to_bufnr(vim.uri_from_bufnr(transcript)), transcript)
  eq(vim.uri_to_bufnr(vim.uri_from_bufnr(composer)), composer)
end

T["an expanded tool output has a resolvable buffer URI"] = function()
  local host = mock_client.new()
  local document = require("forge.rpc").active.document
  host:handle(document, function(request)
    local params = request.spec.params
    if params.operation == "close" then request:reply({}) return end
    request:reply({ more = false, snapshot = { document = params.document, revision = 0,
      block = { { id = "output", text = { "Tool result" },
        metadata = { decoration = {}, target = {}, editable_region = {} } } } } })
  end)
  local owner = require("forge.views.harness.tool_output").open({
    session_id = "test", input = {}, window = vim.api.nvim_get_current_win(), is_current = function() return true end,
  })
  MiniTest.finally(function() pcall(owner.close) end)
  wait_until(function() return buffer.find_row(0, "Tool result") end, "tool output did not open")
  eq(vim.startswith(vim.api.nvim_buf_get_name(0), "ToolOutput://"), true)
  eq(vim.uri_to_bufnr(vim.uri_from_bufnr(0)), owner.content.buffer)
end

local function question(id, requirement)
  return { id = id, requirement = requirement, content = { revision = 1, header = id, question = "Which layout?", options = {
    { id = "tabs", label = "Tabs", description = "Compact" }, { id = "sidebar", label = "Sidebar", description = "Wide" },
  } }, resolution = { kind = "pending" }, discussion = {} }
end

local function open_questions()
  vim.o.columns = 120
  vim.o.lines = 45
  require("forge").setup({ harness = { provider = "mock" } })
  local questions = require("forge.views.harness.questions")
  local picker = require("forge.views.picker")
  stub(picker, "focus_taking_settle_ms", nil)
  local answer = require("forge.rpc").active.question_answer_batch
  local client = mock_client.new()
  client:defer(answer)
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
  MiniTest.finally(function() pcall(picker.close) end)
  questions.open(state, host)
  return {
    state = state, client = client, answer = answer, questions = questions, host = host,
    picker = picker, select_answer = select_answer,
  }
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

T["failed_answer_reopens_with_a_notice_and_reuses_its_operation_id"] = function()
  local scene = open_questions()
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  local last_answer = scene.client:take(scene.answer)
  local notices = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local failed_operation = last_answer.spec.params.operation_id
  last_answer:fail("Answer could not be saved")
  assert(not scene.picker.is_open("questions") and scene.questions.count(scene.state) == 2,
    "a failed final answer reopened the picker or resolved the question")
  assert(notices:messages()[1]:find("<leader>e", 1, true), "the failure notice did not name the reopen key")
  scene.questions.open(scene.state, scene.host)
  local shown = vim.tbl_map(function(item) return item.text end, scene.picker._state_for_test().spec.page_list[1].content_list)
  assert(vim.tbl_contains(shown, "Not saved: Answer could not be saved"), "reopened questions hid the failure")
  keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf })
  if scene.picker.is_open("questions") then keymap.invoke("<CR>", { buffer = scene.picker._state_for_test().buf }) end
  last_answer = scene.client:take(scene.answer)
  eq(last_answer.spec.params.operation_id, failed_operation)
end

T["add_first_jumplist_entry_opens_the_model_picker"] = function()
  require("forge").setup({ harness = { provider = "mock" } })
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:respond(rpc.provider_model_pin_list, {})
  host:respond(rpc.provider_model_jumplist_get, {})
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, false) end)
  require("forge.views.harness.model_picker").open({
    host = { win = vim.api.nvim_get_current_win() }, provider = "mock",
    model_list = { { id = "cedar", reasoning = { "low" } } },
    edit_jumplist = true, on_confirm = function() end,
  })

  keymap.invoke("J")
  keymap.invoke("<CR>")
  local page = picker._state_for_test().spec.page_list[1]
  eq({ page.title, page.option_list[1].id }, { "Select Model", "cedar" })
end

T["effort_keys_apply_only_the_latest_complete_jumplist_choice"] = function()
  local state = require("forge.session").harness
  local keymap_setup = require("forge.shared.keymap_setup")
  local rpc = require("forge.rpc")
  local changes = {}
  local host = mock_client.new()
  host:respond(rpc.provider_model_jumplist_get, mock_client.recording("model-jumplist.json"))
  host:handle(rpc.active.state_get, function(request)
    request:reply({ session = state.session, capability = state.capability })
  end)
  host:handle(rpc.active.configure, function(request) changes[#changes + 1] = request.spec.params end)
  local header
  stub(require("forge.shared.winbar"), "apply", function(_, _, segments)
    header = table.concat(vim.tbl_map(function(segment) return segment.text end, segments))
  end)
  state.transcript_win = vim.api.nvim_get_current_win()
  state.session = { id = "effort", provider = "fixture_alpha", model = "default", resolved_model = "sol", effort = "default" }
  state.capability = { effort_selection = true, fast_mode = true }
  dofile("nvim/plugins/forge/tests/support/activity.lua").set_busy(state, false)
  state.model_provider = "fixture_alpha"
  state.model_list = { { id = "sol", reasoning = { "low", "medium", "high", "xhigh" }, default_reasoning = "medium" },
    { id = "astra", reasoning = { "high", "xhigh" }, default_reasoning = "high", service_tiers = { "fast" },
      default_context_window = "small", context_window = { { id = "small" }, { id = "large" } } } }
  local composer = buffer.scratch()
  state.composer_buf = composer
  require("forge.views.harness.commands").bind(state)
  local timers = {}
  local original = vim.defer_fn
  stub(vim, "defer_fn", function(callback, delay)
    if delay ~= 400 then return original(callback, delay) end
    timers[#timers + 1] = callback
  end)
  local key = keymap_setup.view_keys_for("harness", "effort_up")[1]
  keymap.invoke(key, { buffer = composer })
  keymap.invoke(key, { buffer = composer })
  keymap.invoke(key, { buffer = composer })
  assert(header:find("astra high*", 1, true), header)
  timers[1]()
  eq(changes, {})
  timers[#timers]()
  eq(changes, { { model = "astra", effort = "high", service_tier = "fast", context_window = "large" } })
end

T["work_after_stop_reuses_the_status_split_without_moving_focus"] = function()
  local transcript, window, _, composer = require("forge.views.harness.layout").open("handoff")
  local status = require("forge.views.harness.status_view").new({
    transcript = { document = "handoff", buffer = transcript },
    transcript_window = window, composer_window = composer,
    alive = function() return true end, notice = error, recover = error,
  })
  MiniTest.finally(function() pcall(status.close, status) end)
  local function publish(name, revision)
    local path = "nvim/plugins/forge/tests/fixtures/protocol/status-" .. name .. ".json"
    local snapshot = vim.json.decode(table.concat(vim.fn.readfile(path), "\n"))
    snapshot.document, snapshot.revision = "handoff:status", revision
    eq(status:accepts(snapshot), true)
    status:publish(snapshot)
  end
  publish("stopping", 1)
  local split = status.window
  eq(vim.api.nvim_win_get_height(split), 3)
  publish("handoff", 2)
  eq(status:handoff(), true)
  eq(status.window, split)
  eq(vim.api.nvim_win_get_height(split), 2)
  eq(vim.api.nvim_get_current_win(), composer)
end

local function timeline_scene()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local with_status = dofile("nvim/plugins/forge/tests/support/presentation_status.lua")
  host:handle(rpc.active.document, function(request)
    local operation = request.spec.params.operation
    if operation == "background_terminals" then
      request:reply({ supported = false })
    elseif operation ~= "open" and operation ~= "sync" and operation ~= "diff_input" and operation ~= "node" then
      assert(operation == "open_view" or operation == "close_view" or operation == "resize" or operation == "close",
        "unexpected transcript operation " .. tostring(operation))
      request:reply({})
    end
  end)
  local function reply(request, result)
    with_status(request.spec.params, function(response) request:reply(response) end)(result)
  end
  local transcript, window, composer, input = require("forge.views.harness.layout").open("history")
  local owner = require("forge.views.harness.transcript_view").open({
    session_id = "history", transcript_buffer = transcript, transcript_window = window,
    composer_buffer = composer, composer_window = input, is_alive = function() return true end, notice = error,
  }, function(_, failure) assert(not failure, failure) end)
  MiniTest.finally(function() pcall(owner.close) end)
  local function take(operation)
    local request = host:take(rpc.active.document)
    eq(request.spec.params.operation, operation)
    return request
  end
  return owner, window, input, take, reply
end

T["confirmed steering replaces the status row in one publication"] = function()
  local owner, _, _, take, reply = timeline_scene()
  local function snapshot(revision, confirmed)
    local function row(id, text)
      return { id = id, text = { text }, metadata = { target = {}, decoration = {}, editable_region = {} } }
    end
    local blocks = { row("commentary", "Reading files") }
    local status = {}
    if confirmed then
      blocks[2] = row("steer:prompt", "Check the notes")
    else
      status[1] = row("harness:staging", "Check the notes")
    end
    return { document = owner.document, revision = revision, block = blocks },
      { document = owner.document .. ":status", revision = revision, block = status }
  end
  local transcript, status = snapshot(0, false)
  reply(take("open"), { transcript = transcript, status = status })
  wait_until(function() return owner.ready end, "transcript did not open")
  local publications = {}
  local publish = owner.status_view.publish
  stub(owner.status_view, "publish", function(view, status)
    publications[#publications + 1] = {
      owner.status_view.snapshot.block[1].id,
      owner.transcript.block["steer:prompt"] ~= nil,
      #status.block,
    }
    publish(view, status)
  end)
  owner.sync()
  transcript, status = snapshot(1, true)
  reply(take("sync"), { snapshot = transcript, status = status })
  wait_until(function() return not owner.syncing end, "steering update did not finish")
  eq(publications, { { "harness:staging", true, 0 } })
end

T["signed response rows show literal signs in folded and expanded transcripts"] = function()
  vim.api.nvim__inspect_cell(1, 0, 0)
  local owner, window, _, take, reply = timeline_scene()
  vim.api.nvim_set_hl(0, "ForgeDeleteBg", { bg = 0x410000 })
  vim.api.nvim_set_hl(0, "ForgeAddBg", { bg = 0x004100 })
  local blocks = mock_client.recording("signed-response.json")
  for revision, block in ipairs(blocks) do
    if revision > 1 then owner.sync() end
    reply(take(revision == 1 and "open" or "sync"), {
      [revision == 1 and "transcript" or "snapshot"] = {
        document = owner.document, revision = revision, block = { block },
      },
    })
    wait_until(function() return owner.ready and not owner.syncing end, "response did not publish")
    vim.cmd("redraw!")
    local lines = vim.api.nvim_buf_get_lines(owner.transcript.buffer, 0, -1, false)
    eq(lines, block.text)
    for row, line in ipairs(lines) do
      if line:match("^[-+]") then
        local position = vim.fn.screenpos(window, row, 1)
        eq(vim.fn.screenstring(position.row, position.col), line:sub(1, 1))
        local background = vim.api.nvim__inspect_cell(1, position.row - 1, position.col + 6)[2].background
        eq(background, line:sub(1, 1) == "-" and 0x410000 or 0x004100)
      end
    end
  end
end

local function edit_timeline(lifecycle, fill)
  local owner, window, _, take, reply = timeline_scene()
  local function publish(revision, rows)
    local function heading(id, kind, display)
      return { id = id, text = { id }, metadata = { target = {}, decoration = {}, editable_region = {},
        node = { id = id, kind = kind, lifecycle = lifecycle, display = display, default_display = display,
          generation = 1, content_revision = revision, loaded_rows = 1, loaded_bytes = #id, order = 0, more = false } } }
    end
    local blocks = { heading("Harvest", "exchange", "full"), heading("Orchard", "tool", rows > 0 and "full" or "heading") }
    if fill then blocks[1].text = vim.fn["repeat"]({ "Harvest" }, vim.api.nvim_win_get_height(window)) end
    if rows > 0 then
      blocks[3] = { id = "fruit", text = vim.fn["repeat"]({ "+ pear" }, rows),
        metadata = { target = {}, decoration = {}, editable_region = {} } }
    end
    reply(take(revision == 1 and "open" or "sync"), {
      [revision == 1 and "transcript" or "snapshot"] = { document = owner.document, revision = revision, block = blocks },
    })
    wait_until(function() return owner.ready and owner.transcript.revision == revision and not owner.applying end,
      "edit did not publish")
  end
  publish(1, 0)
  vim.api.nvim_set_current_win(window)
  vim.api.nvim_win_set_cursor(window, { vim.api.nvim_buf_line_count(owner.transcript.buffer), 2 })
  return owner, window, take, publish
end

T["expanding a timeline edit keeps the heading in place"] = MiniTest.new_set({
  parametrize = { { "live", -1 }, { "live", 0 }, { "live", 1 }, { "settled", 1 } },
})
T["expanding a timeline edit keeps the heading in place"]["across the window boundary"] = function(lifecycle, overflow)
  local owner, window, take, publish = edit_timeline(lifecycle)
  local height = vim.api.nvim_win_get_height(window) - (vim.wo[window].winbar == "" and 0 or 1)
  local screen = vim.fn.winline()
  eq(owner.toggle_heading(window), true)
  take("node"):reply({})
  publish(2, height - 2 + overflow)
  eq({ vim.api.nvim_get_current_line(), vim.fn.col("."), vim.fn.winline() }, { "Orchard", 3, screen })
end

T["paging and collapsing a live edit keep the heading under the cursor"] = function()
  local owner, window, take, publish = edit_timeline("live")
  local screen = vim.fn.winline()
  eq(owner.toggle_heading(window), true)
  take("node"):reply({})
  publish(2, 1)
  owner.set_section("Orchard", true, true)
  local page = take("node")
  eq(page.spec.params.action, "load_more")
  page:reply({})
  publish(3, vim.api.nvim_win_get_height(window) * 2)
  eq({ vim.api.nvim_get_current_line(), vim.fn.col("."), vim.fn.winline() }, { "Orchard", 3, screen })
  eq(owner.toggle_heading(window), true)
  take("node"):reply({})
  publish(4, 0)
  eq({ vim.api.nvim_get_current_line(), vim.fn.col("."), vim.fn.winline() }, { "Orchard", 3, screen })
end

T["a heading on the last screen row stays there when its body opens"] = function()
  local owner, window, take, publish = edit_timeline("settled", true)
  vim.cmd("normal! zb")
  local screen = vim.fn.winline()
  eq(owner.toggle_heading(window), true)
  take("node"):reply({})
  publish(2, vim.api.nvim_win_get_height(window))
  vim.cmd("redraw")
  eq({ vim.api.nvim_get_current_line(), vim.fn.winline() }, { "Orchard", screen })
end

T["a delayed expansion respects cursor movement and resumes following new output at the tail"] = function()
  local owner, window, take, publish = edit_timeline("live")
  eq(owner.toggle_heading(window), true)
  local request = take("node")
  vim.api.nvim_win_set_cursor(window, { 1, 3 })
  owner.sync()
  request:reply({})
  local height = vim.api.nvim_win_get_height(window)
  publish(2, height * 2)
  eq(vim.api.nvim_win_get_cursor(window), { 1, 3 })
  vim.cmd("normal! Gzb")
  -- The node reply requested another sync after the queued streaming update.
  publish(3, height * 3)
  eq(vim.api.nvim_win_get_cursor(window)[1], vim.api.nvim_buf_line_count(owner.transcript.buffer))
end

local function survey_timeline()
  local owner, window, input, take, reply = timeline_scene()
  local height = vim.api.nvim_win_get_height(window)
  local function publish(revision, lifecycle)
    local exchange = { id = "survey", kind = "exchange", lifecycle = lifecycle, display = "full",
      default_display = "full", generation = 1, content_revision = revision, loaded_rows = 1,
      loaded_bytes = 6, order = 0, more = false }
    local blocks = {
      { id = "survey", text = { "Survey" }, metadata = { node = exchange, target = {}, decoration = {}, editable_region = {} } },
      { id = "results", text = vim.fn["repeat"]({ "Observation" }, height + revision * 5),
        metadata = { target = {}, decoration = {}, editable_region = {},
          layout = { indent = 2, marker = { text = "*", capture = "ForgeHarnessResponse" } } } },
    }
    if revision > 1 then owner.sync() end
    reply(take(revision == 1 and "open" or "sync"), {
      [revision == 1 and "transcript" or "snapshot"] = { document = owner.document, revision = revision, block = blocks },
    })
    wait_until(function() return owner.ready and not owner.syncing end, "survey did not publish")
  end
  publish(1, "live")
  vim.api.nvim_set_current_win(input)
  return owner, window, publish
end

T["timeline follows the bottom across focus changes and leaves history in place"] = function()
  local owner, window, publish = survey_timeline()
  local input = vim.api.nvim_get_current_win()
  vim.api.nvim_win_call(window, function() vim.cmd("normal! ggzt") end)
  publish(2, "live")
  eq(vim.fn.line("w0", window), 1)
  vim.api.nvim_set_current_win(window)
  vim.cmd("normal! Gzb")
  publish(3, "live")
  eq(vim.fn.line("w$", window), vim.api.nvim_buf_line_count(owner.transcript.buffer))
  vim.cmd("normal! ggzt")
  vim.api.nvim_set_current_win(input)
  publish(4, "settled")
  eq(vim.fn.line("w0", window), 1)
end

T["live output follows the last row when a timestamp scrolls above the window"] = function()
  local owner, window, publish = survey_timeline()
  owner.follow_tail()
  local transcript = owner.transcript.buffer
  local first = vim.fn.line("w0", window)
  vim.api.nvim_buf_set_extmark(transcript, vim.api.nvim_create_namespace(""), first - 1, 0, {
    virt_lines = { { { "A minute ago", "Comment" } } }, virt_lines_above = true,
  })
  owner.follow_tail()
  eq(vim.fn.line("w$", window), vim.api.nvim_buf_line_count(transcript))
  publish(2, "live")
  eq(vim.fn.line("w$", window), vim.api.nvim_buf_line_count(transcript))
end

T["disabling auto-scroll keeps the timeline still through streaming and the final reply"] = function()
  local owner, window, publish = survey_timeline()
  owner.set_auto_scroll(false)
  owner.follow_tail()
  local top = vim.fn.line("w0", window)
  publish(2, "live")
  eq(vim.fn.line("w0", window), top)
  owner.follow_tail()
  top = vim.fn.line("w0", window)
  publish(3, "settled")
  eq(vim.fn.line("w0", window), top)
end

T["completed response anchors to the visible commentary steer and skips unconfirmed steering"] = function()
  local owner, window, input, take, reply = timeline_scene()
  local function row(id, capture, kind, parent)
    return { id = id, text = { id }, metadata = {
      target = {}, decoration = {}, editable_region = {},
      layout = { indent = parent and 4 or 2, marker = { text = "●", capture = capture } },
      node = { id = id, kind = kind, parent = parent, display = "full", default_display = "full",
        lifecycle = "settled", generation = 1, content_revision = 1, loaded_rows = 1, loaded_bytes = #id,
        order = 0, more = false },
    } }
  end
  reply(take("open"), { transcript = { document = owner.document, revision = 0, block = {} } })
  wait_until(function() return owner.ready end, "transcript did not open")
  vim.api.nvim_set_current_win(input)
  local answer = row("answer", "ForgeHarnessResponse", "message")
  answer.text = vim.fn["repeat"]({ "answer" }, vim.api.nvim_win_get_height(window) + 1)
  owner.sync()
  reply(take("sync"), { snapshot = { document = owner.document, revision = 1, block = {
    row("original", "ForgeHarnessPrompt", "message"),
    row("thinking", "ForgeHarnessThinking", "exchange"),
    row("reading", "ForgeHarnessProgress", "thought"),
    row("confirmed", "ForgeHarnessPrompt", "message", "reading"),
    row("pending", "ForgeHarnessUnconfirmedPrompt", "message", "reading"),
    answer,
  } } })
  wait_until(function() return not owner.syncing end, "response did not publish")
  eq(vim.api.nvim_win_call(window, function() return vim.fn.winsaveview().topline end), 4)
  eq(vim.api.nvim_get_current_win(), input)
end

T["timeline_gap_keys_wait_for_the_published_remaining_count"] = function()
  local owner, window, _, take, reply = timeline_scene()
  local function snapshot(revision)
    local gap = mock_client.recording("timeline-gap.json")
    gap.remaining = gap.remaining - revision * 10
    return { document = owner.document, revision = revision, block = {
      { id = "context", text = { "" }, metadata = { target = {}, decoration = {}, editable_region = {},
        gaps = { gap }, gutter = { { placement = "inline", position = { row = 0, column = 0 },
          priority = 100, chunk = { { text = "↑ ", capture = "ForgeDiffGapArrow" },
            { text = tostring(gap.remaining), capture = "ForgeDiffGapCount" } } } } } },
      { id = "source", text = { "inserted();" }, metadata = { target = {}, decoration = {}, editable_region = {} } },
    } }
  end
  reply(take("open"), { transcript = snapshot(0) })
  wait_until(function() return owner.ready end, "transcript did not open")
  local state = require("forge.session").harness
  state.transcript_win, state.transcript_buf, state.transcript_view = window, owner.transcript.buffer, owner
  require("forge.views.harness.commands").attach_transcript(state.transcript_buf)
  vim.api.nvim_set_current_win(window)
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
  keymap.feed(".<CR><Tab>")
  for revision = 0, 1 do
    local request = take("diff_input")
    local captured = request.spec.params.input
    eq({ captured.block, captured.action, captured.revision },
      { "context", "source_gap:up:" .. (22 - revision * 10) .. ":timeline:gap", revision })
    request:reply({})
    reply(take("sync"), { snapshot = snapshot(revision + 1) })
  end
  wait_until(function() return owner.transcript.revision == 2 and not owner.applying end, "gap did not refresh")
  eq(vim.api.nvim_win_get_cursor(window), { 1, 0 })
end

T["timeline_edit_keys_open_the_live_file_and_return_to_the_diff_row"] = function()
  local owner, window, _, take, reply = timeline_scene()
  local root = temp.directory("timeline-orchard")
  local path = root .. "/orchard.txt"
  vim.fn.writefile({ "Inventory", "ripe peaches", "Total" }, path)
  local transcript = owner.transcript.buffer
  reply(take("open"), { transcript = { document = owner.document, revision = 0, block = {
    { id = "orchard-edit", text = { "     ripe pears" }, metadata = {
      target = {}, decoration = {}, editable_region = {},
      source_lines = { { row = 0, path = "orchard.txt", line = 2, bytes = #"ripe pears" } },
    } },
  } } })
  wait_until(function() return owner.ready end, "transcript did not open")
  local state = require("forge.session").harness
  state.session = { id = "history", workspace = root }
  state.transcript_win, state.transcript_buf, state.transcript_view = window, transcript, owner
  require("forge.views.harness.commands").attach_transcript(transcript)
  vim.api.nvim_set_current_win(window)
  for _, key in ipairs({ "<CR>", "." }) do
    vim.api.nvim_win_set_cursor(window, { 1, 7 })
    keymap.feed(key)
    eq(vim.fs.normalize(vim.api.nvim_buf_get_name(0)), path)
    eq(vim.api.nvim_win_get_cursor(0), { 2, 2 })
    keymap.feed(",")
    eq(vim.api.nvim_get_current_win(), window)
    eq(vim.api.nvim_win_get_cursor(window), { 1, 7 })
  end
end

T["navigation_during_transcript_refresh_survives_publication"] = function()
  local owner, window, input, take, reply = timeline_scene()
  local function snapshot(revision)
    return { document = owner.document, revision = revision, block = vim.tbl_map(function(row)
      return { id = "row:" .. row, text = { "response row " .. row },
        metadata = { target = {}, decoration = {}, editable_region = {} } }
    end, vim.fn.range(1, 60 + revision)) }
  end
  reply(take("open"), { transcript = snapshot(0) })
  wait_until(function() return owner.ready end, "transcript did not open")
  vim.api.nvim_set_current_win(window)
  vim.api.nvim_win_set_cursor(window, { 12, 4 })
  owner.sync()
  local refreshed = take("sync")
  vim.api.nvim_win_set_cursor(window, { 15, 5 })
  vim.api.nvim_set_current_win(input)
  reply(refreshed, { snapshot = snapshot(1) })
  wait_until(function() return owner.transcript.revision == 1 and not owner.applying end, "refresh did not publish")
  eq(vim.api.nvim_win_get_cursor(window), { 15, 5 })
  eq(vim.api.nvim_get_current_win(), input)
end

local function stub_path_matcher()
  stub(package.loaded, "snacks.picker.core.matcher", {
    new = function()
      return {
        fuzzy = function(_, path, _, characters)
          return vim.fn.matchfuzzypos({ path }, table.concat(characters), { matchseq = 1 })[3][1]
        end,
      }
    end,
  })
end

local function stub_file_walk(root, skip, paths)
  local search = require("forge.views.harness.suggestions.file_search")
  stub(search, "walk", function(index, actual_skip)
    eq(index.root, vim.fs.normalize(root))
    eq(actual_skip, skip)
    index.paths = table.concat(paths, "\0") .. "\0"
    local ready = index.ready
    index.ready = nil
    ready(index.paths)
  end)
end

T["path suggestions stream through a pipe and rank matches locally"] = function()
  local root = temp.directory("suggestions-pipe")
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  stub_path_matcher()
  local command, options, publish
  local process_count = 0
  local original_executable
  original_executable = stub(vim.fn, "executable", function(name)
    if name == "fd" then return 1 end
    return original_executable(name)
  end)
  stub(vim.fn, "jobstart", function() error("path discovery opened a terminal job") end)
  stub(vim, "system", function(args, settings, done)
    process_count = process_count + 1
    command, options, publish = args, settings, done
    return { is_closing = function() return true end }
  end)

  local source = require("forge.views.harness.suggestions.file_paths").new({ menu_limit = 5 })
  local composer = buffer.scratch({}, { filetype = "ForgeHarnessInput" })
  local prompt = require("forge.shared.prompt")
  vim.api.nvim_set_current_buf(composer)
  stub(prompt, "get", function() return {} end)
  stub(prompt, "workspace", function() return root end)
  stub(prompt, "capture_owner", function() return function() return true end end)

  local token, items = "/goal impl @.PLANS", nil
  source:get_completions({ cursor = { 1, #token }, line = token, bufnr = composer, id = 1 }, function(response)
    items = response.items
  end)
  eq(command and command[1], "fd")
  eq(options.cwd, root)
  eq(options.stdout, true)
  eq(vim.tbl_contains(command, "--print0"), true)
  eq(vim.tbl_contains(command, "--exclude=.git/"), true)
  publish({ code = 0, stdout = ".plans/\0.notes/\0.notes/readme.md\0", stderr = "" })
  wait_until(function() return items end, "path suggestions did not publish")
  errors:assert_none()
  eq(#items, 1)
  eq(items[1].label, "@.plans/")
  eq(items[1].textEdit.range.start.character, #"/goal impl ")
  eq(items[1].kind, vim.lsp.protocol.CompletionItemKind.Folder)
  eq(process_count, 1)
end

T["source_opened_from_transcript_or_composer_keeps_editor_gutter"] = function()
  local root = temp.directory("harness-gutter")
  vim.wo.number, vim.wo.relativenumber, vim.wo.statuscolumn = true, true, "%l "
  local _, transcript, _, composer = require("forge.views.harness.layout").open("gutter")
  for _, window in ipairs({ transcript, composer }) do
    vim.api.nvim_set_current_win(window)
    eq({ vim.wo.number, vim.wo.relativenumber }, { false, false })
    local file = window == transcript and "transcript.lua" or "composer.lua"
    vim.fn.writefile({ "return true" }, root .. "/" .. file)
    require("forge.views.harness.source_actions").open_file(root, { path = file })
    eq(vim.fn.expand("%:t"), file)
    eq({ vim.wo.number, vim.wo.relativenumber, vim.wo.statuscolumn }, { true, true, "%l " })
    vim.cmd.tabclose()
  end
end

T["path suggestions find files and directories without Git"] = function()
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  local root = temp.directory("suggestions")
  stub_path_matcher()
  stub_file_walk(root, { ".git", "node_modules", "generated" }, { "source/", "source/empty/", "source/café menu.lua" })
  local other = temp.directory("other-suggestions")
  vim.fn.writefile({}, other .. "/outside-launch-root")
  local previous = vim.fn.getcwd()
  MiniTest.finally(function() pcall(vim.api.nvim_set_current_dir, previous) end)
  vim.api.nvim_set_current_dir(root)
  local FilePaths = require("forge.views.harness.suggestions.file_paths")
  vim.api.nvim_set_current_dir(previous)
  local harness = require("forge.session").harness
  harness.session = { workspace = other }
  local source = FilePaths.new({ walker_skip = { "generated" }, menu_limit = 5 })
  local composer = buffer.scratch({}, { filetype = "ForgeHarnessInput" })
  vim.api.nvim_set_current_buf(composer)
  local function matches(query, context_id)
    local line = "Look at @" .. query
    buffer.set(composer, line .. " here")
    vim.api.nvim_win_set_cursor(0, { 1, #line })
    local result
    source:get_completions({ line = line .. " here", cursor = { 1, #line }, bufnr = composer, id = context_id or 1 },
      function(response) result = response end)
    wait_until(function() return result end, "workspace suggestions did not finish")
    assert(#errors == 0, table.concat(errors:messages(), " "):gsub("%s+", " "))
    return result
  end
  local all = matches("")
  assert(#all.items == 3, "Expected three walked paths, got " .. #all.items)
  local fuzzy = matches("s/cfm")
  eq(#fuzzy.items, 1)
  eq(fuzzy.items[1].textEdit, {
    newText = "@source/café menu.lua",
    range = { start = { line = 0, character = 8 }, ["end"] = { line = 0, character = 14 } },
  })
  local directory = matches("s/emt")
  eq(directory.items[1].kind, vim.lsp.protocol.CompletionItemKind.Folder)
  eq(directory.items[1].textEdit.newText, "@source/empty/")
  eq(directory.is_incomplete_forward and directory.is_incomplete_backward, true)
  eq(matches("nomatch").items, {})
  harness.session = { workspace = temp.directory("empty-suggestions") }
  eq(#matches("", 2).items, 3)
end

T["Backspace and the opt-in mapping delete an accepted path as one edit"] = function()
  local composer = require("forge.views.harness.layout").create_composer_buffer("suggestions-deletion")
  vim.api.nvim_set_current_buf(composer)
  vim.opt.backspace = { "indent", "eol", "start" }
  local commands = require("forge.views.harness.commands")
  commands.bind_pending_composer({ composer_buf = composer })
  eq(keymap.find("q", { buffer = composer }), nil)
  stub(require("forge.infra.config").options.keymaps.harness, "delete_completed_path", "q")
  commands.bind_pending_composer({ composer_buf = composer })
  local source = require("forge.views.harness.suggestions.file_paths").new()
  local path = "source/café menu.é"
  local label = "@" .. path
  local function accept(prefix, suffix)
    buffer.set(composer, prefix .. "@ca" .. suffix)
    local first = #prefix
    source:execute({ bufnr = composer }, {
      data = { root = vim.fn.getcwd(), path = path },
      textEdit = { newText = label, range = {
        start = { line = 0, character = first }, ["end"] = { line = 0, character = first + 3 },
      } },
    }, function() end, function()
      vim.api.nvim_buf_set_text(composer, 0, first, 0, first + 3, { label })
    end)
  end

  accept("see ", "")
  keymap.feed("A<BS><Esc>")
  eq(vim.api.nvim_get_current_line(), "see ")
  keymap.feed("u")
  eq(vim.api.nvim_get_current_line(), "see " .. label)
  keymap.feed("A<Esc>q")
  eq(vim.api.nvim_get_current_line(), "see ")
  keymap.feed("u")
  eq(vim.api.nvim_get_current_line(), "see " .. label)
  keymap.feed("Aq<Esc>")
  eq(vim.api.nvim_get_current_line(), "see " .. label .. "q")
  keymap.feed("q")
  eq(vim.api.nvim_get_current_line(), "see " .. label)
  keymap.feed("q")
  eq(vim.api.nvim_get_current_line(), "see ")

  local input = require("forge.text.input")
  stub(require("forge.text.service"), "initialize", function() end)
  input.attach(composer, { kind = "prompt", root = vim.fn.getcwd() })
  MiniTest.finally(function() pcall(input.detach, composer) end)
  accept("open ", " please")
  keymap.feed("0iNow <Esc>")
  vim.api.nvim_win_set_cursor(0, { 1, #("Now open " .. label) })
  keymap.feed("i<BS>it<Esc>")
  eq(vim.api.nvim_get_current_line(), "Now open it please")

  buffer.set(composer, "see @draft")
  keymap.feed("A<BS>q<Esc>")
  eq(vim.api.nvim_get_current_line(), "see @drafq")
end

T["path suggestions page large workspaces without losing matches"] = function()
  stub_path_matcher()
  local search = require("forge.views.harness.suggestions.file_search")
  local walks, pending = 0, nil
  stub(search, "walk", function(index)
    walks, pending = walks + 1, index
    index.stop = function() end
  end)
  local source = require("forge.views.harness.suggestions.file_paths").new({ menu_limit = 3 })
  local composer = buffer.scratch({}, { filetype = "ForgeHarnessInput" })
  vim.api.nvim_set_current_buf(composer)
  local function request(query, callback)
    local token = "@" .. query
    buffer.set(composer, token .. " ")
    vim.api.nvim_win_set_cursor(0, { 1, #token })
    return source:get_completions({ cursor = { 1, #token }, line = token .. " ", bufnr = composer, id = 1 }, callback)
  end
  local stale, initial = false, nil
  request("old", function() stale = true end)
  request("", function(response) initial = response.items end)
  eq(walks, 1)
  local paths = {}
  for i = 1, 4096 do paths[i] = ("src/nested/file-%d"):format(i) end
  paths[#paths + 1] = "pkg/src/needle.lua"
  pending.paths = table.concat(paths, "\0") .. "\0"
  pending.ready(pending.paths)
  wait_until(function() return initial end, "bare @ never published")
  eq(stale, false)
  eq(#initial, 3)
  local function matches(query)
    local items
    request(query, function(response) items = response.items end)
    wait_until(function() return items end, "filtered @ never published")
    return items
  end
  eq(matches("src/")[1].label, "@pkg/src/needle.lua")
  eq(matches("src/ndl")[1].label, "@pkg/src/needle.lua")
  eq(#matches("file"), 3)
  eq(matches("file-4096")[1].label, "@src/nested/file-4096")
  eq(walks, 1)
end

T["path suggestions follow explicit parent paths"] = function()
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  stub_path_matcher()
  local ancestor = temp.directory("suggestions-ancestor")
  local root = ancestor .. "/parent/launch"
  stub_file_walk(root, { ".git", "node_modules" }, { "local-empty/" })
  vim.fn.mkdir(root .. "/local-empty", "p")
  vim.fn.mkdir(ancestor .. "/parent/sibling/subempty", "p")
  vim.fn.mkdir(ancestor .. "/parent/node_modules", "p")
  vim.fn.writefile({}, ancestor .. "/parent/sibling/README.md")
  vim.fn.writefile({}, ancestor .. "/parent/top-level.lua")
  vim.fn.writefile({}, ancestor .. "/ancestor.txt")

  local previous = vim.fn.getcwd()
  vim.api.nvim_set_current_dir(root)
  local source = require("forge.views.harness.suggestions.file_paths").new({ menu_limit = 10 })
  vim.api.nvim_set_current_dir(previous)

  local composer = buffer.scratch({}, { filetype = "ForgeHarnessInput" })
  vim.api.nvim_set_current_buf(composer)
  local function matches(query)
    local line = "Look at @" .. query
    buffer.set(composer, line .. " here")
    vim.api.nvim_win_set_cursor(0, { 1, #line })
    local result
    source:get_completions({ cursor = { 1, #line }, line = line .. " here", bufnr = composer, id = 1 },
      function(response) result = response.items end)
    wait_until(function() return result end, "parent suggestions did not finish")
    errors:assert_none()
    return result
  end
  local function labels(query)
    local result = vim.tbl_map(function(item) return item.label end, matches(query))
    table.sort(result)
    return result
  end

  eq(labels(""), { "@local-empty/" })
  eq(labels("../"), { "@../launch/", "@../sibling/", "@../top-level.lua" })
  local siblings = matches("../sib")
  eq(#siblings, 1)
  local sibling = siblings[1]
  eq(sibling.kind, vim.lsp.protocol.CompletionItemKind.Folder)
  eq(sibling.textEdit, {
    newText = "@../sibling/",
    range = { start = { line = 0, character = 8 }, ["end"] = { line = 0, character = 15 } },
  })
  eq(labels("../sibling/"), { "@../sibling/README.md", "@../sibling/subempty/" })
  eq(matches("../sibling/rea")[1].kind, vim.lsp.protocol.CompletionItemKind.File)
  eq(labels("../sibling/subempty/"), {})
  eq(labels("../missing/"), {})
  eq(labels("../../anc"), { "@../../ancestor.txt" })
  eq(labels(""), { "@local-empty/" })
end

T["editor_ask_key_appends_to_the_active_draft_without_submitting"] = function()
  local session = require("forge.session")
  local layout = require("forge.views.harness.layout")
  local function displayed_session(id, draft)
    local state = session.new_harness_state()
    state.session = { id = id }
    state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab = layout.open(id)
    session.register_harness(id, state)
    buffer.set(state.composer_buf, draft)
    return state
  end
  local source_window = vim.api.nvim_get_current_win()
  local source_path = temp.file(".ts", { "const name = 'example'", "console.log(name)" })
  vim.cmd.edit(vim.fn.fnameescape(source_path))
  local source = vim.api.nvim_get_current_buf()
  local active = displayed_session("editor-ask-active", "Draft already in progress")
  local other = displayed_session("editor-ask-other", "Leave this draft alone")
  session.select_harness(other)
  session.activate_session(active.session.id)
  mock_client.new()
  local binding = assert(vim.iter(require("plugins.forge")[1].keys):find(function(mapping) return mapping[1] == "A" end))
  vim.keymap.set(binding.mode, binding[1], binding[2])

  vim.api.nvim_set_current_win(source_window)
  vim.api.nvim_win_set_cursor(source_window, { 1, 6 })
  keymap.feed("v3lA<Esc>")
  eq(vim.api.nvim_get_current_win(), active.composer_win)
  eq(buffer.lines(active.composer_buf), {
    "Draft already in progress", "", "File: " .. source_path, "Location: line 1", "", "> name", "", "",
  })

  vim.api.nvim_set_current_win(source_window)
  vim.api.nvim_win_set_cursor(source_window, { 2, 0 })
  keymap.feed("A<Esc>")
  eq(vim.api.nvim_get_current_win(), source_window)
  keymap.feed("VA<Esc>")
  eq(vim.api.nvim_get_current_win(), active.composer_win)
  eq(buffer.lines(active.composer_buf), {
    "Draft already in progress", "", "File: " .. source_path, "Location: line 1", "", "> name", "",
    "File: " .. source_path, "Location: line 2", "", "> console.log(name)", "", "",
  })
  eq(buffer.text(other.composer_buf), "Leave this draft alone")
  eq(buffer.lines(source), { "const name = 'example'", "console.log(name)" })

  local invoked = false
  vim.keymap.set("n", "A", function() invoked = true end, { buffer = source })
  vim.api.nvim_set_current_win(source_window)
  keymap.feed("A")
  eq(invoked, true)
  eq(vim.api.nvim_get_current_win(), source_window)
end

T["editor_ask_key_starts_typing_below_the_source_fence"] = function()
  local session = require("forge.session")
  local workspace = temp.directory("editor-quote")
  local source_path = vim.fs.joinpath(workspace, "example.lua")
  vim.fn.writefile({ "local value = 42", "return value" }, source_path)
  vim.cmd.edit(vim.fn.fnameescape(source_path))
  local source_window = vim.api.nvim_get_current_win()
  local active = session.new_harness_state()
  active.session = { id = "editor-quote", workspace = workspace }
  active.transcript_buf, active.transcript_win, active.composer_buf, active.composer_win, active.timeline_tab =
    require("forge.views.harness.layout").open(active.session.id)
  session.register_harness(active.session.id, active)
  session.activate_session(active.session.id, "mock")
  mock_client.new()
  local binding = assert(vim.iter(require("plugins.forge")[1].keys):find(function(mapping) return mapping[1] == "A" end))
  vim.keymap.set(binding.mode, binding[1], binding[2])

  vim.api.nvim_set_current_win(source_window)
  vim.api.nvim_win_set_cursor(source_window, { 1, 0 })
  keymap.feed("VjAWhat does this return?<Esc>")
  eq(vim.api.nvim_get_current_win(), active.composer_win)
  eq(buffer.lines(active.composer_buf), {
    "```lua example.lua#L1-L2", "local value = 42", "return value", "```", "What does this return?",
  })
end

T["editor_prompt_captures_visual_text_and_active_session_before_input"] = function()
  local session = require("forge.session")
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:respond(rpc.active.input_get, { revision = 0, messages = {}, suspended = false })
  host:respond(rpc.active.input_apply, { revision = 1, suspended = false })
  local requests = host.requests
  require("plugins.forge")[1].config(nil, { text_correction = { enabled = false } })
  local source = temp.file(".lua", { "local naïve = true", "return naïve" })
  vim.cmd.edit(vim.fn.fnameescape(source))
  local source_buffer = vim.api.nvim_get_current_buf()
  local function bound_state(id)
    local state = session.new_harness_state()
    state.session = { id = id }
    state.composer_buf = buffer.scratch({ "Unsent composer draft" })
    session.register_harness(id, state)
    require("forge.views.harness.input_state").attach(state, function() end)
    return state
  end
  local active = bound_state("active")
  local other = bound_state("other")
  session.select_harness(other)
  session.activate_session("active", "mock")
  vim.keymap.set("x", "<F6>", "<Cmd>ForgeAsk<CR>")
  vim.api.nvim_win_set_cursor(0, { 1, 6 })
  keymap.feed("v4l<F6>")
  local editor_buffer = vim.api.nvim_get_current_buf()
  eq(vim.bo[editor_buffer].filetype, "ForgeEditorPrompt")
  local notices = notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  buffer.set(editor_buffer, { "/task refresh" })
  keymap.feed("<C-s>")
  wait_until(function() return notices[1] end, "editor prompt did not reject the retired command")
  eq(buffer.text(editor_buffer), "/task refresh")
  eq(#requests, 2)
  buffer.set(source_buffer, { "Edited while the input was open" })
  session.activate_session("other", "mock")
  buffer.set(editor_buffer, { "What does this name represent?" })
  keymap.feed("<C-s>")
  wait_until(function() return requests[3] end, "editor prompt did not submit")
  local submitted = requests[3].spec
  eq(submitted.session_id, "active")
  eq(submitted.method, "session.active.input.apply")
  local message = submitted.params.action.message
  eq(message.can_steer, true)
  eq(message.purpose, { kind = "user" })
  eq(message.text, ("Answer the question about the code below without changing files.\n\n"
    .. "What does this name represent?\n\nFile: %s\nLocation: line 1\n\n    naïve")
    :format(vim.api.nvim_buf_get_name(source_buffer)))
  eq(buffer.text(active.composer_buf), "Unsent composer draft")
  eq(buffer.text(other.composer_buf), "Unsent composer draft")
  eq(vim.api.nvim_get_current_buf(), source_buffer)
end

T["editor prompt keeps the original session through tab changes"] = function()
  stub(require("forge.text.service"), "initialize", function() end)
  local session = require("forge.session")
  local prompts = require("forge.shared.prompt")
  local model = { id = "different", label = "Different", reasoning = { "low", "high" } }
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:respond(rpc.active.input_get, { revision = 0, messages = {}, suspended = false })
  host:respond(rpc.active.input_apply, { revision = 1, suspended = false })
  host:handle(rpc.active.provider_skill_list, function(request)
    request:reply({ { name = request.spec.session_id .. "-skill", enabled = true } })
  end)
  host:respond(rpc.active.configure, {})
  local requests = host.requests
  require("plugins.forge")[1].config(nil, {})
  local first_workspace, second_workspace = temp.directory("editor-destination"), temp.directory("child-destination")
  local function state(id, workspace)
    local owner = session.new_harness_state()
    owner.session = { id = id, provider = "mock", workspace = workspace, model = model.id, effort = "low" }
    owner.capability = { model_selection = true, catalog = { skill = true } }
    owner.model_list, owner.model_provider = { model }, "mock"
    session.register_harness(id, owner)
    require("forge.views.harness.input_state").attach(owner, function() end)
    return owner
  end
  local first, second = state("editor", first_workspace), state("child-parent", second_workspace)
  local source = temp.file(".lua", { "local value = 42" })
  local image = temp.file(".png", {})
  vim.cmd.edit(vim.fn.fnameescape(source))
  session.select_harness(first)
  session.activate_session("editor", "mock")
  vim.cmd("ForgeInline")
  local editor = assert(prompts.get(vim.api.nvim_get_current_buf()))
  eq(prompts.workspace(editor), first_workspace)
  session.select_harness(second)
  local function skill_labels(owner)
    local result
    require("forge.views.harness.suggestions.prompt_commands").new():get_completions({
      line = "$", cursor = { 1, 1 }, bufnr = owner.buffer,
    }, function(response) result = vim.tbl_map(function(item) return item.label end, response.items) end)
    wait_until(function() return result end, "skill lookup did not finish")
    return result
  end
  eq(skill_labels(editor), { "$editor-skill" })
  local function effort_up(owner)
    require("forge.shared.view_command_set").invoke(owner.commands, "effort_up", {})
  end
  effort_up(editor)
  local configured = vim.iter(requests):find(function(request) return request.spec.method == "session.active.configure" end).spec
  eq({ configured.session_id, configured.params.effort }, { "editor", "high" })
  local function attach_image(owner)
    vim.api.nvim_paste(image, false, -1)
    wait_until(function() return #require("forge.shared.prompt.attachment").capture(owner.buffer).attachments == 1 end,
      "image did not become an attachment")
  end
  attach_image(editor)
  keymap.feed("<C-s>")
  wait_until(function()
    return vim.iter(requests):any(function(request)
      return request.spec.method == "session.active.input.apply" and request.spec.params.action.message ~= nil
    end)
  end, "editor draft did not reach Harness")
  local sent = vim.iter(requests):find(function(request)
    return request.spec.method == "session.active.input.apply" and request.spec.params.action.message ~= nil
  end).spec
  eq({ sent.session_id, sent.params.action.message.attachments }, { "editor", { image } })
  local message = sent.params.action.message
  eq(vim.split(message.text, "\n\n", { plain = true })[2], "[Image #1]")

end

local function recall_composer()
  local session = require("forge.session")
  local state = session.new_harness_state()
  state.composer_buf = buffer.scratch({ "" })
  state.composer_win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(state.composer_win, state.composer_buf)
  MiniTest.finally(function() pcall(vim.api.nvim_buf_delete, state.composer_buf, { force = true }) end)
  session.select_harness(state)
  require("forge.infra.config").setup({})
  require("forge.shared.prompt.attachment").attach(state.composer_buf, function() end)
  local history = require("forge.views.harness.prompt_history")
  history.attach(state.composer_buf)
  return state, history
end

local function indexed_history_fixture()
  local state, history = recall_composer()
  local response = { session = { id = "recall-session" }, runtime_epoch = "recall-owner" }
  require("forge.views.harness.snapshot").apply(state, response)
  return state, history, response
end

T["indexed_prompt_recall_reads_one_entry_per_step_and_returns_to_the_draft"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:defer(rpc.active.prompt_history_record)
  host:defer(rpc.session.prompt_history_recall)
  local requests = host.requests
  local state, history, response = indexed_history_fixture()
  local attachment = require("forge.shared.prompt.attachment")
  local draft = "Inspect Report"
  local newer = "C:/current/report.txt"
  local older = "C:/earlier/report.txt"
  local label = "[File #1]"
  local function recalled(path)
    return { text = draft .. label, attachments = { path }, placement = { { offset = #draft, label = label } } }
  end
  local newest_cursor = "9007199254740995"
  local next_cursor = "9007199254740994"
  eq(#requests, 0)
  history.record({ text = draft, attachments = { newer } })
  eq(requests[1].spec, { session_id = "recall-session", method = "session.active.prompt.history.record",
    params = { text = draft, attachments = { newer } } })
  history.previous()
  history.previous()
  eq(#requests, 1)
  eq(buffer.text(state.composer_buf), "")
  requests[1]:reply({ recorded = true })
  eq(requests[2].spec, { method = "session.prompt.history.recall", params = {} })
  requests[2]:reply({ entry = { cursor = newest_cursor, draft = { text = draft .. label, attachments = { newer } } } })
  eq(attachment.capture(state.composer_buf), recalled(newer))
  eq(requests[3].spec.params, { before = newest_cursor })
  requests[3]:reply({ entry = { cursor = next_cursor, draft = { text = draft, attachments = { older } } } })
  eq(attachment.capture(state.composer_buf), recalled(older))
  eq(vim.api.nvim_win_get_cursor(state.composer_win), { 1, #draft + #label - 1 })
  history.previous()
  eq(requests[4].spec.params, { before = next_cursor })
  requests[4]:reply({ entry = vim.NIL })
  response.snapshot_revision = 1
  require("forge.views.harness.snapshot").apply(state, response)
  history.previous()
  eq(#requests, 4)
  history.next()
  eq(attachment.capture(state.composer_buf), recalled(newer))
  history.previous()
  eq(attachment.capture(state.composer_buf), recalled(older))
  eq(#requests, 4)
  history.next()
  history.next()
  eq(attachment.capture(state.composer_buf), { text = "", attachments = {} })
  history.previous()
  eq(requests[5].spec.params, {})
  requests[5]:reply({ entry = vim.NIL })
end

T["indexed_prompt_recall_ignores_responses_after_edits_navigation_or_owner_change"] = function()
  local host = mock_client.new()
  host:defer(require("forge.rpc").session.prompt_history_recall)
  local requests = host.requests
  local state, history, response = indexed_history_fixture()
  local recalled = { entry = { cursor = "300", draft = { text = "Recalled", attachments = {} } } }
  history.previous()
  buffer.set(state.composer_buf, "Edited while the host was reading")
  requests[1]:reply(recalled)
  eq(buffer.text(state.composer_buf), "Edited while the host was reading")
  buffer.set(state.composer_buf, "")
  history.previous()
  history.next()
  history.previous()
  requests[2]:reply(recalled)
  eq(buffer.text(state.composer_buf), "")
  requests[3]:reply(recalled)
  eq(buffer.text(state.composer_buf), "Recalled")
  history.previous()
  response.runtime_epoch = "replacement-owner"
  require("forge.views.harness.snapshot").apply(state, response)
  requests[4]:reply({ entry = { cursor = "299", draft = { text = "Earlier", attachments = {} } } })
  eq(buffer.text(state.composer_buf), "Recalled")
  buffer.set(state.composer_buf, "")
  history.previous()
  local session = require("forge.session")
  session.select_harness(session.new_harness_state())
  session.select_harness(state)
  requests[5]:reply(recalled)
  eq(buffer.text(state.composer_buf), "")
  history.previous()
  vim.api.nvim_win_set_buf(state.composer_win, buffer.scratch({ "" }))
  requests[6]:reply(recalled)
  eq(buffer.text(state.composer_buf), "")
end

T["pending_composer_keeps_native_cursor_movement_without_requesting_recall"] = function()
  local host = mock_client.new()
  local state = recall_composer()
  require("forge.views.harness.commands").bind_pending_composer(state)
  keymap.invoke("<Up>")
  buffer.set(state.composer_buf, { "First line", "Second line" })
  vim.api.nvim_win_set_cursor(state.composer_win, { 2, 0 })
  keymap.invoke("<Up>")
  keymap.feed("", "x")
  eq(vim.api.nvim_win_get_cursor(state.composer_win), { 1, 0 })
  keymap.invoke("<Down>")
  keymap.feed("", "x")
  eq(vim.api.nvim_win_get_cursor(state.composer_win), { 2, 0 })
  host:expect_no_request(require("forge.rpc").session.prompt_history_recall)
end

T["status_tree_preserves_controls_and_question_branch"] = function()
  vim.o.columns = 120
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  local current_time, tick = 0, nil
  local datetime = require("forge.integrations.datetime")
  stub(datetime, "now_override", function() return 18 end)
  local status
  stub(vim.uv, "now", function() return current_time end)
  stub(require("forge.infra.render_loop"), "every", function(_, callback)
    tick = function() callback(current_time) end
    return function() tick = nil end
  end)
  local snapshot = vim.json.decode(table.concat(vim.fn.readfile("nvim/plugins/forge/tests/fixtures/protocol/status-layout.json"), "\n"))
  local commands = require("forge.shared.view_command_set").new()
  require("forge.shared.view_command_set").register(commands, "cancel", function() end)
  require("forge.shared.view_command_set").register(commands, "reopen_question", function() end)
  local transcript_buffer, transcript_window, composer_buffer, composer_window = require("forge.views.harness.layout").open("status-layout")
  local transcript = require("forge.buffer").open("status-layout", { buffer = transcript_buffer, generated = true,
    expected_changedtick = vim.api.nvim_buf_get_changedtick(transcript_buffer), preserve_view = true })
  status = require("forge.views.harness.status_view").new({ transcript = transcript,
    transcript_window = transcript_window, composer_window = composer_window, alive = function() return true end,
    notice = function(message) error(message) end, recover = function() error("unexpected recovery") end })
  MiniTest.finally(function() pcall(status.close, status) pcall(require("forge.buffer").close, transcript) end)
  status:render({ questions = { questions = {
    { content = { question = "Should this apply to all sessions?" }, resolution = { kind = "pending" } },
  } } }, commands)
  eq(status:accepts(snapshot), true)
  status:publish(snapshot)
  eq(status.content.lines[1]:find("  Working · 2/4 checks finished", 1, true), 1)
  local clock_marks = vim.api.nvim_buf_get_extmarks(status.buffer, status.clock_namespace, 0, -1, { details = true })
  eq(#clock_marks, 2)
  eq(clock_marks[1][4].virt_text[1][1], " · 18s")
  eq(clock_marks[2][4].virt_text[1][1], " · 15s")
  eq(status.content.lines[1]:find("<C-c> cancel · <leader>e answer questions │ ", 1, true) ~= nil, true)
  local thought = vim.iter(status.content.highlights):find(function(highlight)
    return highlight.capture == "ForgeHarnessFooterThought"
  end)
  eq(thought.row, 0)
  eq(status.content.lines[1]:sub(thought.column + 1, thought.column + 13), "Reviewing the")
  eq(status.content.lines[#status.content.lines], "└ Should this apply to all sessions?")
  eq(vim.api.nvim_get_current_win(), composer_window)
  eq(vim.api.nvim_buf_line_count(composer_buffer) > 0, true)
  local marks = vim.api.nvim_buf_get_extmarks(status.buffer, status.animation_namespace, 0, -1, { details = true })
  eq(#marks, 2)
  local check_mark = marks[2]
  eq(check_mark[2], 3)
  local marker_column = status.content.lines[4]:find("⠋", 1, true) - 1
  eq(check_mark[3], marker_column)
  current_time = require("forge.render.spinner").circle_frame_interval_ms
  tick()
  wait_until(function()
    return vim.api.nvim_buf_get_extmark_by_id(status.buffer, status.animation_namespace, check_mark[1], { details = true })[3].virt_text[1][1] == "◓"
  end, "check tree spinner did not advance")
end

T["status_agents_branch_coexists_with_question_branch"] = function()
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  local datetime = require("forge.integrations.datetime")
  stub(datetime, "now_override", function() return 44 end)
  stub(vim.uv, "now", function() return 0 end)
  vim.o.columns = 200
  local snapshot = vim.json.decode(table.concat(vim.fn.readfile("nvim/plugins/forge/tests/fixtures/protocol/status-agents.json"), "\n"))
  local commands = require("forge.shared.view_command_set").new()
  require("forge.shared.view_command_set").register(commands, "cancel", function() end)
  require("forge.shared.view_command_set").register(commands, "reopen_question", function() end)
  local transcript_buffer, transcript_window, _, composer_window = require("forge.views.harness.layout").open("status-agents")
  local transcript = require("forge.buffer").open("status-agents", { buffer = transcript_buffer, generated = true,
    expected_changedtick = vim.api.nvim_buf_get_changedtick(transcript_buffer), preserve_view = true })
  local status = require("forge.views.harness.status_view").new({ transcript = transcript,
    transcript_window = transcript_window, composer_window = composer_window, alive = function() return true end,
    notice = function(message) error(message) end, recover = function() error("unexpected recovery") end })
  MiniTest.finally(function() pcall(status.close, status) pcall(require("forge.buffer").close, transcript) end)
  status:render({ questions = { revision = 1, questions = {
    { content = { question = "Should this apply to all sessions?" }, resolution = { kind = "pending" } },
  } } }, commands)
  eq(status:accepts(snapshot), true)
  status:publish(snapshot)
  local lines = status.content.lines
  eq(lines[1]:find(" │ Waiting on the explorers", 1, true) ~= nil, true)
  eq(lines[2], "├ Agents · 3 running")
  eq(lines[3], "│ └ scout · model-a · medium")
  eq(lines[4], "│   ◐ orchard-1 ·   6/6 · Tracing reservation admission    ◐ orchard-2 · 12/13")
  eq(lines[5], "│   └ ◐ harvest · scout · model-a · medium · 0/0")
  eq(lines[#lines], "└ Should this apply to all sessions?")
  local clock_marks = vim.api.nvim_buf_get_extmarks(status.buffer, status.clock_namespace, 0, -1, { details = true })
  eq(#clock_marks, 4)
  eq(clock_marks[1][4].virt_text[1][1], " · 44s")
  eq(clock_marks[2][4].virt_text[1][1], "  43s")
  eq(clock_marks[3][4].virt_text[1][1], "  43s")
  eq(clock_marks[4][4].virt_text[1][1], " · 43s")
  local thought_text = vim.iter(status.content.highlights):filter(function(highlight)
    return highlight.capture == "ForgeHarnessFooterThought"
  end):map(function(highlight)
    return lines[highlight.row + 1]:sub(highlight.column + 1, highlight.end_column)
  end):totable()
  eq(thought_text, { "Waiting on the explorers.", "Tracing reservation admission" })
  eq(vim.iter(status.content.highlights):any(function(highlight)
    return highlight.capture == "@markup.strong.markdown_inline"
  end), false)
  local marks = vim.api.nvim_buf_get_extmarks(status.buffer, status.animation_namespace, 0, -1, { details = true })
  local spinner_rows = {}
  for _, mark in ipairs(marks) do
    if mark[2] > 0 then
      spinner_rows[#spinner_rows + 1] = mark[2]
      eq(lines[mark[2] + 1]:sub(mark[3] + 1, mark[3] + #"◐"), "◐")
    end
  end
  eq(spinner_rows, { 3, 3, 4 })
end

T["status_keeps_two_agent_previews_and_spinners_on_one_row"] = function()
  local row = "  ◐ apples  3.2m · 14/15 · First thought    ◐ pears  3.2m · 28/29 · Second thought"
  local first_start = row:find("First thought", 1, true) - 1
  local second_start = row:find("Second thought", 1, true) - 1
  local first_spinner = row:find("◐", 1, true) - 1
  local second_spinner = row:find("◐", first_spinner + 2, true) - 1
  local function range(start_column, end_column)
    return { start = { row = 1, column = start_column }, ["end"] = { row = 1, column = end_column } }
  end
  local snapshot = { block = { { id = "agents", text = { "Working", row }, metadata = {
    status = { row = 0, animated = true },
    thought = { range(first_start, first_start + #"First thought"), range(second_start, second_start + #"Second thought") },
    decoration = {
      { range = { start = { row = 0, column = 0 }, ["end"] = { row = 2, column = 0 } }, capture = "ForgeStatusHint" },
      { range = range(first_spinner, first_spinner + #"◐"), capture = "ForgeTimelineStatusSpinner" },
      { range = range(second_spinner, second_spinner + #"◐"), capture = "ForgeTimelineStatusSpinner" },
      { range = range(first_start, first_start + #"First"), capture = "ForgeMarkdownEmphasis", priority = 110 },
      { range = range(second_start, second_start + #"Second"), capture = "ForgeMarkdownEmphasis", priority = 110 },
    },
  } } } }
  local content = require("forge.views.harness.status_hint").compose(snapshot, {}, {}, 120)
  eq(content.lines[2], row)
  eq(#content.spinners, 2)
  local row_highlight = vim.iter(content.highlights):find(function(highlight)
    return highlight.row == 1 and highlight.column == nil
  end)
  eq(row_highlight.capture, "ForgeStatusHint")
  local thought_text = vim.iter(content.highlights):filter(function(highlight)
    return highlight.capture == "ForgeHarnessFooterThought" and highlight.row == 1
  end):map(function(highlight)
    return row:sub(highlight.column + 1, highlight.end_column)
  end):totable()
  eq(thought_text, { "First thought", "Second thought" })
  eq(vim.iter(content.highlights):any(function(highlight)
    return highlight.capture == "ForgeMarkdownEmphasis"
  end), false)
end

T["status_split_grows_to_sixteen_rows"] = function()
  vim.o.lines = 60
  local transcript_buffer, transcript_window, _, composer_window =
    require("forge.views.harness.layout").open("status-height")
  local transcript = require("forge.buffer").open("status-height", { buffer = transcript_buffer, generated = true,
    expected_changedtick = vim.api.nvim_buf_get_changedtick(transcript_buffer), preserve_view = true })
  local status = require("forge.views.harness.status_view").new({ transcript = transcript,
    transcript_window = transcript_window, composer_window = composer_window, alive = function() return true end,
    notice = error, recover = error })
  MiniTest.finally(function() pcall(status.close, status) pcall(require("forge.buffer").close, transcript) end)
  local lines = vim.tbl_map(function(index) return "Agent row " .. index end, vim.fn.range(1, 24))
  vim.bo[status.buffer].modifiable = true
  vim.api.nvim_buf_set_lines(status.buffer, 0, -1, false, lines)
  vim.bo[status.buffer].modifiable = false
  status.content, status.content_width = { lines = lines }, vim.api.nvim_win_get_width(transcript_window)
  status.window = vim.api.nvim_open_win(status.buffer, false, {
    split = "above", win = composer_window, height = 1, focusable = false, mouse = false,
  })
  status:resize()
  eq(vim.api.nvim_win_get_height(status.window), 16)
end

T["control_responsiveness"] = function()
local state = require("forge.session").harness
local rpc = require("forge.rpc")
local host = mock_client.new()
local history = require("forge.views.harness.prompt_history")
local picker = require("forge.views.picker")
local catalog = require("forge.views.harness.provider_catalog")
local notifications = require("forge.infra.notifications")
local original_configure = require("forge.views.harness.model_settings").configure
local composer = buffer.scratch()
state.session = { id = "responsive", provider = "mock", model = "test", effort = "medium" }
state.composer_buf, state.composer_win = composer, vim.api.nvim_get_current_win()
dofile("nvim/plugins/forge/tests/support/activity.lua").set_busy(state, true)
state.queue = {}
local routed, configured = {}, {}
require("forge.views.harness.model_settings").configure = function(params, completed)
  configured[#configured + 1] = { params = params, completed = completed }
end
do
  stub(history, "record", function() end)
  local controls = {
    { "/config", "open_config" },
    { "/skills", "open_skill_picker" }, { "/mcp", "open_mcp_picker" }, { "/rename", "rename_session" },
    { "/sessions", "open_session_picker" }, { "/s", "open_session_picker" },
    { "/last", "open_last_session" },
    { "/provider", "select_provider" }, { "/questions", "reopen_question" },
  }
  local routed_method = {}
  for _, control in ipairs(controls) do
    local command, method = unpack(control)
    if not routed_method[method] then
      routed_method[method] = true
      local owner = method == "reopen_question" and require("forge.views.harness.session_sync") or require("forge.views.harness.session_actions")
      stub(owner, method, function() routed[#routed + 1] = method end)
    end
    buffer.set(composer, { command })
    require("forge.views.harness.commands").queue_submit()
    eq(routed[#routed], method)
    eq(buffer.text(composer), "")
    assert(#state.queue == 0, command .. " waited behind active work")
  end
  local requests_before_discovery = #host.requests
  state.model_provider, state.model_list = "mock", { { id = "test", reasoning = { "low", "medium", "high" } } }
  local delivered = false
  catalog.models(false, function(models) delivered = models[1].id == "test" end)
  assert(delivered and #host.requests == requests_before_discovery, "warm model controls waited for provider discovery")
  state.capability = { model_selection = true }
  state.composer_win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(state.composer_win, composer)
  catalog.clear()
  state.model_list, state.model_provider = nil, nil
  host:respond(rpc.provider_model_pin_list, {})
  host:defer(rpc.active.provider_model_list)
  require("forge.views.harness.model_settings").select_model()
  assert(picker._state_for_test().spec.page_list[1].empty_text == "Loading models...",
    "cold model selection did not open immediately")
  picker.close()
  host:take(rpc.active.provider_model_list):reply({ { id = "test", reasoning = { "low", "high" } } })
  assert(not picker.is_open(), "late model discovery reopened a cancelled picker")
  state.capability.fast_mode = true
  state.model_provider, state.model_list = state.session.provider, {
    { id = "test", is_default = true, service_tiers = { "fast" },
      context_window = { { id = "small" }, { id = "large" } } },
  }
  state.session.service_tier = "default"
  require("forge.views.harness.model_settings").select_model()
  local model_page = picker._state_for_test().spec.page_list[1]
  eq(model_page.column_headers, { "Model", "Context", "Speed", "Description" })
  keymap.invoke("<Right>")
  keymap.invoke("<Tab>")
  keymap.invoke("<Right>")
  keymap.invoke("<CR>")
  eq({ configured[#configured].params.context_window, configured[#configured].params.service_tier }, { "large", "fast" })
  catalog.clear()
  state.model_list, state.model_provider = nil, nil
  state.capability.effort_selection = true
  local reported
  notifications.error = function(message) reported = message end
  require("forge.views.harness.model_settings").select_effort()
  assert(picker.is_open(), "cold effort selection did not open immediately")
  host:take(rpc.active.provider_model_list):fail("catalog unavailable")
  assert(not picker.is_open() and reported == "catalog unavailable",
    "failed effort discovery left a permanent loading picker")
  require("forge.views.harness.model_settings").configure = original_configure
  -- Send the first change immediately. The next batch waits for its acknowledgement.
  local configuration_request = {}
  host:handle(rpc.active.configure, function(request)
    assert(request.spec.session_id == state.session.id)
    configuration_request[#configuration_request + 1] = request
  end)
  local applied
  require("forge.views.harness.model_settings").configure({ effort = "high" }, function(result) applied = result end)
  assert(#configuration_request == 1 and configuration_request[1].spec.params.effort == "high",
    "active configuration waited for work to stop before reaching the session owner")
  configuration_request[1]:reply({})
  assert(applied == true, "successful active configuration was reported as unsuccessful")
  dofile("nvim/plugins/forge/tests/support/activity.lua").set_busy(state, false)
  state.task_operation = nil
  configuration_request = {}
  local first_applied, second_applied
  require("forge.views.harness.model_settings").configure({ shell = "system" }, function(result) first_applied = result end)
  require("forge.views.harness.model_settings").configure({ show_sticky_prompt = false }, function(result) second_applied = result end)
  eq(#configuration_request, 1)
  eq(configuration_request[1].spec.params, { shell = "system" })
  assert(first_applied == nil and second_applied == nil)
  state.session.shell = "system"
  configuration_request[1]:reply({})
  eq(#configuration_request, 2)
  eq(configuration_request[2].spec.params, { show_sticky_prompt = false })
  assert(first_applied == true and second_applied == nil)
  state.session.show_sticky_prompt = false
  configuration_request[2]:reply({})
  assert(first_applied == true and second_applied == true,
    "successive idle configuration edits lost their result callbacks")
  local resource_picker = require("forge.views.harness.provider_picker")
  local mutations = {}
  host:respond(rpc.active.provider_skill_list, { { name = "first", enabled = true }, { name = "second", enabled = true } })
  host:respond(rpc.active.provider_mcp_list, {
    { name = "first", enabled = true, status = "connected" },
    { name = "second", enabled = true, status = "connected" },
  })
  local function capture_mutation(request)
    mutations[#mutations + 1] = request
  end
  host:handle(rpc.settings_skill_set_enabled, capture_mutation)
  host:handle(rpc.settings_mcp_set_enabled, capture_mutation)
  for _, resource in ipairs({ "skills", "mcp" }) do
    mutations = {}
    catalog.clear()
    resource_picker["open_" .. resource]({ host = { window_list = { state.composer_win }, control_win = state.composer_win } })
    for _, index in ipairs({ 1, 1, 2 }) do
      local current = picker._state_for_test()
      current.spec.action_list[1].callback({ option = current.spec.page_list[1].option_list[index] })
    end
    assert(#mutations == 3, resource .. " blocked another edit while a selection was pending")
    local current = picker._state_for_test()
    assert(current.spec.page_list[1].subtitle == "Changes pending")
    assert(current.spec.page_list[1].option_list[1].value.enabled == true
      and current.spec.page_list[1].option_list[2].value.enabled == false,
      resource .. " failed to display the newest desired selections")
    mutations[1]:reply({ enabled = false })
    assert(picker._state_for_test().spec.page_list[1].option_list[1].value.enabled == true,
      resource .. " allowed an older result to replace a newer selection")
    picker.close()
  end
end
end
local harness_view = dofile("nvim/plugins/forge/tests/support/harness_view.lua")

T["a completed skill change reaches its session and refreshes the next listing"] = function()
  local rpc = require("forge.rpc")
  local catalog = require("forge.views.harness.provider_catalog")
  local host = mock_client.new()
  local enabled, change = true, nil
  host:handle(rpc.active.provider_skill_list, function(request)
    request:reply({ { name = "prune", enabled = enabled } })
  end)
  host:handle(rpc.settings_skill_set_enabled, function(request)
    change, enabled = request.spec, request.spec.params.enabled
    request:reply({ state = "completed" })
  end)
  local owner = { session = { id = "orchard", provider = "mock", workspace = "grove" } }
  local function listed()
    local skills
    catalog.skills(false, function(result) skills = result end, owner)
    return assert(skills, "the skill list did not arrive")[1].enabled
  end
  eq(listed(), true)
  local outcome
  catalog.set_skill_enabled("prune", false, function(result, failure)
    outcome = { state = result and result.state, failure = failure }
  end, nil, "workspace", owner)
  eq(outcome, { state = "completed" })
  eq({ change.session_id, change.params }, { "orchard", { name = "prune", enabled = false, scope = "workspace" } })
  eq(listed(), false)
end

T["retained_view_activation"] = function()
  local state = harness_view.attach()
  assert(not state.transcript_view, "startup opened the retained session before synchronization")
  local pending_title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  assert(not pending_title:find("rxw", 1, true) and not pending_title:find("mock", 1, true),
    "startup displayed stale permissions or model: " .. pending_title)
  harness_view.activate(state)
  assert(not state.initial_snapshot_pending, "initial snapshot did not release startup presentation")
  assert(vim.wo[state.transcript_win].breakindent, "native attachment discarded Harness continuation indentation")
  assert(vim.wo[state.composer_win].winbar == "", "composer still displays key hints")
end

T["attachment_adopts_document_and_input_without_startup_reads"] = function()
  local rpc = require("forge.rpc")
  local client = require("forge.client")
  local state, mock = harness_view.attach()
  local session_open = require("forge.views.harness.session_open")
  local requested = session_open.attachment(state.transcript_win)
  eq(requested.viewport_rows, vim.api.nvim_win_get_height(state.transcript_win))
  local result = { session = state.session, attachment = {
    request_id = requested.request_id, execution_ready = false,
    input = { revision = 19, messages = {}, suspended = true },
    document = {
      transcript = mock.snapshot(requested.document_id, "Attached transcript"),
      status = mock.snapshot(requested.document_id .. ":status", "Idle"),
    },
  }, runtime_epoch = "opened-owner" }
  assert(session_open.bind_attachment(result, requested))
  mock.host.requests = {}
  require("forge.views.harness.session_sync").activate_snapshot(result, nil, state, require("forge.views.harness.commands").bind)
  wait_until(function() return buffer.find_row(state.transcript_buf, "Attached transcript") end, "bundled transcript did not render")
  mock.host:expect_no_request(rpc.active.state_get)
  mock.host:expect_no_request(rpc.active.input_get)
  mock.host:expect_no_request(rpc.active.provider_model_list)
  eq(#mock.initial, 0)
  eq(mock.sync_count, 0)
  eq(state.input.revision, 19)
  eq(state.provider_ready, false)
  mock.host:publish("session_readiness", { runtime_epoch = "older-owner", request_id = requested.request_id,
    execution_ready = true }, state.session.id)
  eq(state.provider_ready, false)
  mock.host:publish("session_readiness", { runtime_epoch = state.runtime_epoch, request_id = requested.request_id,
    execution_ready = true }, state.session.id)
  eq(state.provider_ready, true)
  eq(client.host_get_generation(), mock.host.generation)
end

T["redrawing local controls leaves the document alone but a status wake refreshes it"] = function()
  local state, mock = harness_view.open()
  wait_until(function() return mock.sync_count > 0 and not state.transcript_view.syncing end, "initial sync did not settle")
  local before = mock.sync_count
  require("forge.views.harness.winbar").render(state)
  eq(mock.sync_count, before)
  mock.host:publish("document_changed", { session_id = state.session.id, revision = state.timeline_revision,
    status_revision = state.status_revision + 1, status = { kind = "working" } }, state.session.id)
  wait_until(function() return mock.sync_count == before + 1 end, "status update did not wake the document")
  eq(state.status.kind, "working")
end

T["a wake replayed during attachment updates the bundled document once"] = function()
  local state, mock = harness_view.attach()
  local opening = require("forge.views.harness.session_open")
  local request = opening.attachment(state.transcript_win)
  local result = mock_client.attachment({ attachment = request }, { session = state.session },
    mock.snapshot(request.document_id, "First harvest"), mock.snapshot(request.document_id .. ":status", "Waiting"))
  result.attachment.publication = { epoch = "orchard", sequence = 1 }
  assert(opening.bind_attachment(result, request))
  stub(require("forge.client"), "adopt_event_cursor", function()
    mock.host:publish("document_changed", { session_id = state.session.id, revision = 1 }, state.session.id)
  end)
  require("forge.views.harness.session_sync").activate_snapshot(result, nil, state, require("forge.views.harness.commands").bind)
  wait_until(function() return mock.sync_count > 0 and not state.transcript_view.syncing end, "replayed wake was lost")
  eq({ #mock.initial, mock.sync_count, state.timeline_revision }, { 0, 1, 1 })
  eq(buffer.line(state.transcript_buf, 1), "First harvest")
end

T["attached_document_recovers_from_a_revision_gap_with_a_fresh_open"] = function()
  local state, mock = harness_view.attach()
  local rpc = require("forge.rpc")
  local session_open = require("forge.views.harness.session_open")
  local requested = session_open.attachment(state.transcript_win)
  local result = { session = state.session, runtime_epoch = "opened-owner", attachment = {
    request_id = requested.request_id, execution_ready = true,
    input = { revision = 0, messages = {}, suspended = false },
    document = { transcript = mock.snapshot(requested.document_id, "Initial passage"),
      status = mock.snapshot(requested.document_id .. ":status", "Idle") },
  } }
  assert(session_open.bind_attachment(result, requested))
  require("forge.views.harness.session_sync").activate_snapshot(result, nil, state, require("forge.views.harness.commands").bind)
  wait_until(function() return state.transcript_view.ready end, "bundled transcript did not render")
  local gap = true
  mock.host:handle(rpc.active.document, function(request)
    local params = request.spec.params
    local status = mock.snapshot(params.document .. ":status", "Idle")
    if params.operation == "open" then
      local transcript = mock.snapshot(params.document, "Recovered passage")
      transcript.revision = 4
      request:reply({ transcript = transcript, status = status })
    elseif params.operation == "sync" and gap then
      gap = false
      request:reply({ patch = { { document = params.document, base = 3, next = 4 } }, status = status })
    elseif params.operation == "sync" then
      request:reply({ patch = {}, status = status })
    else
      request:reply({})
    end
  end)
  state.transcript_view.sync()
  wait_until(function() return buffer.find_row(state.transcript_buf, "Recovered passage") end,
    "revision gap reused the initial attachment")
  eq(state.transcript_view.transcript.revision, 4)
end

T["previous_prompt_refills_the_transcript_and_retries_from_the_same_block"] = function()
  local state, mock = harness_view.attach()
  local rpc = require("forge.rpc")
  local loaded = false
  mock.host:handle(rpc.active.document, function(request)
    local params = request.spec.params
    local result = {}
    if params.operation == "open" then
      result.transcript = mock.snapshot(params.document, "Current passage")
      result.status = mock.snapshot(params.document .. ":status", "Idle")
      result.history_pending = true
    elseif params.operation == "navigate_prompt" then
      if loaded then result.anchor = { block = "earlier", position = { row = 0, column = 0 } } end
    elseif params.operation == "history_before" then
      assert(not loaded)
      loaded = true
      result.snapshot = mock.snapshot(params.document, "Current passage")
      result.snapshot.revision = 1
      local older = mock.snapshot(params.document, "Earlier passage").block[1]
      older.id = "earlier"
      table.insert(result.snapshot.block, 1, older)
      result.status = mock.snapshot(params.document .. ":status", "Idle")
    elseif params.operation == "sync" then
      result.patch = {}
      result.status = mock.snapshot(params.document .. ":status", "Idle")
      result.history_pending = not loaded
    end
    vim.schedule(function() request:reply(result) end)
  end)
  harness_view.activate(state)
  require("forge.views.harness.timeline_actions").jump_prompt(-1)
  wait_until(function()
    return loaded and vim.api.nvim_get_current_line() == "Earlier passage"
  end, "previous prompt did not cross the loaded history boundary")
  assert(buffer.find_row(state.transcript_buf, "Current passage"))
end

T["failed_fork_preserves_the_provisional_and_parent_drafts"] = function()
  local parent, mock = harness_view.open()
  local fork = require("forge.rpc").session.fork
  mock.host:defer(fork)
  parent.capability.native_fork = true
  buffer.set(parent.composer_buf, { "Parent draft" })
  require("forge.views.harness.session_actions").fork_session()
  local child = require("forge.session").harness
  assert(child ~= parent and child.session == nil, "fork did not reserve a provisional composer")
  buffer.set(child.composer_buf, { "Provisional draft" })
  local request = mock.host:take(fork)
  assert(request.spec.params.attachment.document_id)
  request:fail("Native checkpoint unavailable")
  eq(buffer.lines(parent.composer_buf), { "Parent draft" })
  eq(buffer.lines(child.composer_buf), { "Provisional draft" })
  eq(child.start_failure, "Native checkpoint unavailable")
end

T["child_timeline_navigation_restores_parent_cursor"] = function()
  local state, mock = harness_view.open()
  local function timeline(document, child)
    local result = mock.snapshot(document, child and { "Child timeline" }
      or { "Main timeline", "Spawned code-explorer-1" })
    result.revision = state.transcript_view.transcript.revision + 1
    if not child then
      result.block[1].metadata.target = { { id = "child", range = {
        start = { row = 1, column = 0 }, ["end"] = { row = 1, column = 23 },
      } } }
    end
    return result
  end
  mock.agent_timeline_fixture = timeline
  state.agent = { children = { { id = "child", nickname = "code-explorer", state = "running" } } }
  mock.staged_response = timeline(state.transcript_view.document, false)
  state.transcript_view.sync()
  vim.api.nvim_set_current_win(state.transcript_win)
  vim.keymap.set("n", ",", "<C-o>")
  local function showing(text)
    return not state.transcript_view.syncing and not state.transcript_view.applying
      and buffer.line(state.transcript_buf, 1) == text
  end
  wait_until(function() return showing("Main timeline") end, "Main timeline did not render")
  for _, key in ipairs({ ".", "<CR>" }) do
    vim.api.nvim_win_set_cursor(state.transcript_win, { 2, 8 })
    keymap.invoke(key)
    wait_until(function() return showing("Child timeline") end, "Child timeline did not render")
    keymap.feed(",")
    wait_until(function() return showing("Main timeline") end, "Comma did not return to the parent timeline")
    eq(vim.api.nvim_win_get_cursor(state.transcript_win), { 2, 8 })
    eq(state.selected_agent_run_id, nil)
  end
end

T["dismissed_plan_approval_reopens_with_committed_answers"] = function()
  local state, mock = harness_view.open()
  local approval = { plan_id = "review-plan", elicitation = {
    revision = 1, answer_revision = 1, question_set = { id = "approval-questions", questions = {
      { id = "mode", header = "Tool approval", question = "Which mode?", allow_freeform = false,
        options = { { label = "ask", description = "Ask for approval" }, { label = "deny", description = "Deny requests" } } },
    } },
    answer = { { question_id = "mode", response = { kind = "selected", option = "ask" }, source = "user" } },
  } }
  local opened, closed, approval_callbacks = 0, 0, nil
  stub(package.loaded, "forge.views.harness.plan_question", { open = function(elicitation, callbacks)
    assert(elicitation == approval.elicitation)
    opened = opened + 1
    approval_callbacks = callbacks
  end, close = function() closed = closed + 1 end })
  local before = #mock.host.requests
  state.active_elicitation = approval
  require("forge.views.harness.session_sync").open_plan_question(true)
  assert(opened == 1)
  mock.host:publish("document_changed", { session_id = "editor-session",
    revision = math.max(state.timeline_revision or 0, state.status_revision or 0) + 1,
    status = { kind = "awaiting_plan_review" } }, "editor-session")
  assert(closed == 0 and state.active_elicitation == approval, "answered review status discarded its explicit confirmation UI")
  approval_callbacks.closed()
  assert(state.active_elicitation == approval)
  assert(approval.elicitation.answer[1].response.option == "ask", "dialog dismissal discarded committed answers")
  require("forge.views.harness.session_sync").open_plan_question(true)
  assert(opened == 2, "dismissed approval questions could not reopen")
  approval_callbacks.closed()
  for index = before + 1, #mock.host.requests do
    local method = mock.host.requests[index].spec.method
    assert(method == "session.active.document", "approval dialog dismissal sent a lifecycle RPC: " .. method)
  end
end

T["null_snapshot_clears_plan_state_after_rejection"] = function()
  local state, mock = harness_view.open()
  local rpc = require("forge.rpc")
  state.access_abbreviation = nil
  local null_snapshot = vim.json.decode([[{
    "goal": null, "goal_execution": null, "active_plan": null,
    "active_elicitation": null,
    "approval": [], "artifact": [], "timeline": []
  }]])
  null_snapshot.session = state.session
  require("forge.views.harness.session_sync").activate_snapshot(null_snapshot)
  assert(state.goal == nil and state.active_elicitation == nil, "startup retained nullable state")
  local synchronized = false
  mock.host:respond(rpc.active.input_get, { revision = 0, messages = {}, suspended = false })
  mock.host:handle(rpc.active.state_get, function(request)
    request:reply(null_snapshot)
    synchronized = true
  end)
  mock.host:publish("state_changed", {}, "editor-session")
  assert(synchronized and not state.state_sync_pending, "reject snapshot synchronization did not settle")
  assert(state.goal == nil and state.active_elicitation == nil, "reject snapshot retained nullable state")
end

T["stale_snapshot_retries_without_losing_waiters"] = function()
  local state, mock = harness_view.open()
  local rpc = require("forge.rpc")
  local completed = 0
  state.runtime_epoch, state.timeline_revision, state.snapshot_revision = "ordering", 10, 20
  state.state_sync_callback = { function(result, failure)
    assert(result and not failure)
    completed = completed + 1
  end }
  mock.host:respond(rpc.active.input_get, { revision = 0, messages = {}, suspended = false })
  mock.host:defer(rpc.active.state_get)
  mock.host:publish("state_changed", {}, "editor-session")
  local stale = { session = state.session }
  stale.runtime_epoch, stale.timeline_revision, stale.snapshot_revision = "ordering", 9, 19
  mock.host:take(rpc.active.state_get):reply(stale)
  assert(completed == 0 and not state.sync_error, "an older snapshot failed pending callers")
  stale.timeline_revision, stale.snapshot_revision = 10, 20
  mock.host:take(rpc.active.state_get):reply(stale)
  assert(completed == 1 and not state.sync_error, "snapshot reconciliation lost a waiting caller")
  assert(buffer.line(state.transcript_buf, 1) == "Native transcript")
end

local function command_permission()
  return { request_id = "navigation", execution_kind = "managed", targets = { {
    target_id = "command", title = "Run command", detail = "whoami.exe /groups", commands = {},
    choices = { { choice_id = "allow_once", label = "Allow once" } },
  } } }
end

T["stale_snapshot_preserves_pending_approval_and_dismissal"] = function()
  local state, mock = harness_view.open()
  local rpc = require("forge.rpc")
  local approval_view = require("forge.views.harness.approval")
  local permission = command_permission()
  local function approval_snapshot(pending)
    return { session = state.session, approval = pending, status = { kind = "working" } }
  end
  mock.host:defer(rpc.active.state_get)
  mock.host:publish("state_invalidated", {}, "editor-session")
  local stale_snapshot = mock.host:take(rpc.active.state_get)
  mock.host:publish("provider_event", { kind = "approval_requested", data = permission }, "editor-session")
  wait_until(approval_view.is_open, "approval did not open")
  stale_snapshot:reply(approval_snapshot({}))
  assert(#state.approval == 1, "a snapshot captured before approval erased the pending request")
  mock.host:take(rpc.active.state_get):reply(approval_snapshot({ permission }))
  keymap.invoke("q")
  assert(not approval_view.is_open() and #state.approval == 1, "q must only dismiss the approval window")
  vim.api.nvim_set_current_win(state.transcript_win)
  local timeline_window = vim.api.nvim_get_current_win()
  mock.host:publish("state_invalidated", {}, "editor-session")
  mock.host:take(rpc.active.state_get):reply(approval_snapshot({ permission }))
  isolation.drain_scheduled_work()
  assert(not approval_view.is_open() and vim.api.nvim_get_current_win() == timeline_window,
    "snapshot refresh reopened a dismissed approval and stole timeline focus")
  local notice = require("forge.views.harness.health").notice(state)
  assert(notice == nil, "dismissed approval replaced the native lifecycle status")
  require("forge.views.harness.session_sync").reopen_question()
  assert(approval_view.is_open(), "explicit reopen must restore the pending approval")
  keymap.invoke("q")
  mock.host:publish("provider_event", { kind = "approval_cancelled", data = { request_id = permission.request_id } }, "editor-session")
  assert(#state.approval == 0 and not state.dismissed_approval_id)
end

T["report_reviews_render_and_send_only_their_own_decision"] = function()
  local _, mock = harness_view.open()
  local rpc = require("forge.rpc")
  local review = require("forge.views.harness.report_review")
  MiniTest.finally(function() pcall(review.close) end)
  mock.host:handle(rpc.markdown_preview, function(request)
    local input = request.spec.params
    request:reply({ generation = input.generation,
      block = { id = input.id, text = { input.source:sub(3) }, metadata = {} } })
  end)
  mock.host:defer(rpc.active.approval_resolve)
  for _, draft in ipairs({ { "first", "close window", "cancel" }, { "next", "close buffer", "cancel" }, { "second", "oN", "deny_once" },
    { "revised", "oY", "allow_once" } }) do
    local id, action, choice = unpack(draft)
    mock.host:publish("provider_event", { kind = "approval_requested", data = {
      request_id = id, execution_kind = "managed", targets = { { target_id = "proposal",
        title = "Submit Forge report · reports/bug/example.md", detail = "# " .. id, commands = {}, choices = {} } },
    } }, "editor-session")
    wait_until(review.is_open, "report review did not open")
    local window = vim.api.nvim_get_current_win()
    local report = vim.api.nvim_get_current_buf()
    eq(buffer.line(report, 1), id)
    eq(vim.bo[report].modifiable, false)
    if action == "close window" then vim.api.nvim_win_close(window, true)
    elseif action == "close buffer" then vim.api.nvim_buf_delete(report, { force = true })
    else keymap.invoke(action, { buffer = report }) end
    wait_until(function() return mock.host.requests[#mock.host.requests].spec.method == "session.active.approval.resolve" end,
      "report decision did not reach Harness")
    local decision = mock.host:take(rpc.active.approval_resolve)
    eq(decision.spec.params.approval_id, id)
    eq(decision.spec.params.answer_list, { { item_id = "proposal", choice_id = choice } })
    decision:reply({ resolved = true })
    mock.host:publish("provider_event", { kind = "approval_resolved", data = { request_id = id } }, "editor-session")
    isolation.drain_scheduled_work()
    eq(review.is_open(), false)
  end
end

T["pending_questions_move_to_status_until_resolved"] = function()
  local state = harness_view.open()
  state.questions = { revision = 1, questions = {
    { content = { question = "Which behavior should the function provide?" }, resolution = { kind = "pending" } },
  } }
  require("forge.views.harness.winbar").refresh()
  assert(table.concat(state.transcript_view.status_view.content.lines, "\n"):find(
    "└ Which behavior should the function provide?", 1, true), "the status omitted pending questions")
  assert(not vim.wo[state.transcript_win].winbar:find("question", 1, true), "question status remained in the winbar")
  state.questions = nil
  require("forge.views.harness.winbar").refresh()
  assert(not table.concat(state.transcript_view.status_view.content.lines, "\n"):find("answer questions", 1, true))
end

T["check_editing_command_refreshes_the_session"] = function()
  local state, fixture = harness_view.open()
  local rpc = require("forge.rpc")
  fixture.host:defer(rpc.active.check_editing_set)
  fixture.host:defer(rpc.active.state_get)

  buffer.set(state.composer_buf, { "/checks edit on" })
  require("forge.views.harness.commands").submit()
  fixture.host:take(rpc.active.check_editing_set):reply({ check_editing = true })
  fixture.host:take(rpc.active.state_get):reply({ session = state.session, check_editing = true })

  local header = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  assert(header:find("rxwce", 1, true), header)
end

T["winbar_reflects_access_and_approval_policy"] = function()
  local state = harness_view.open()
  for _, sandbox in ipairs({ true, false }) do
    state.session.access = { sandbox = sandbox }
    for _, access in ipairs({ "r", "rx", "rw", "rxw", "rwx", "rxwx" }) do
      for _, approval in ipairs({ "ask", "deny", "allow" }) do
        for _, check_editing in ipairs({ false, true }) do
          state.check_editing = check_editing
          state.access_abbreviation, state.session.approval_mode = access, approval
          require("forge.views.harness.winbar").refresh()
          local winbar = vim.wo[state.transcript_win].winbar
          local displayed = vim.api.nvim_eval_statusline(winbar, { use_winbar = true, maxwidth = 200 }).str
          local yolo = access == "rxwx" and approval == "allow" and not sandbox
          local policy_label = access .. (({ deny = "dx", allow = "ax" })[approval] or "")
            .. (check_editing and "ce" or "")
          assert(displayed:find(policy_label .. " · ", 1, true), displayed)
          assert(not displayed:find("check editing", 1, true), "check editing retained a separate field")
          assert(not displayed:find(" · " .. approval .. " · ", 1, true), "approval retained a separate field")
          assert((displayed:find("YOLO · ", 1, true) ~= nil) == yolo, displayed)
          local policy_capture = access:find("w", 1, true) and "ForgeHarnessPrompt" or "ForgeHarnessReadOnlyPrompt"
          assert(winbar:find("%#" .. policy_capture .. "#" .. policy_label .. "%*", 1, true),
            "policy lost its access highlight")
          assert((winbar:find("ForgeHarnessYoloIndicator", 1, true) ~= nil) == yolo)
          assert(not displayed:find("•", 1, true), "winbar mixed separator sizes")
          local _, dots = displayed:gsub("·", "")
          local _, gray_dots = winbar:gsub("%%#ForgeStatusHint# · %%%*", "")
          assert(dots > 0 and gray_dots == dots, "winbar separator inherited a value's highlight: " .. winbar)
          assert((displayed:find(" · sandbox · mock", 1, true) ~= nil) == sandbox,
            "sandbox must precede the model only when enabled")
        end
      end
    end
  end
end

local function displayed_permission(state)
  local winbar = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  return winbar:match("rx%a* · change pending") or winbar:match("rx%a*")
end

T["permission_marker_tracks_overlapping_commands_without_previewing_access"] = function()
  local state, mock = harness_view.open()
  state.access_abbreviation = "rxwx"
  local permission = require("forge.rpc").active.permission_set
  local notices = notify.capture({ notifications = true })
  mock.host:defer(permission)
  buffer.set(state.composer_buf, { "/yolo" })
  require("forge.views.harness.commands").submit()
  local first = mock.host:take(permission)
  eq(displayed_permission(state), "rxwx · change pending")
  require("forge.views.harness.task_commands").toggle_write()
  local second = mock.host:take(require("forge.rpc").active.permission_set)
  second:reply({})
  eq(displayed_permission(state), "rxwx · change pending")
  first:fail("Permission change rejected")
  eq(displayed_permission(state), "rxwx")
  eq(notices:messages(), { "Permission change rejected" })
end

T["permission_marker_ignores_a_previous_owner_reply"] = function()
  local state, mock = harness_view.open()
  state.access_abbreviation = "rxwx"
  local command = require("forge.rpc").active.permission_set
  mock.host:defer(command)
  require("forge.views.harness.task_commands").toggle_write()
  local old = mock.host:take(command)
  eq(displayed_permission(state), "rxwx · change pending")
  mock.host:publish("session_configured", { snapshot = {
    session = state.session, runtime_epoch = "replacement", access_abbreviation = "rx",
  } }, state.session.id)
  eq(displayed_permission(state), "rx")
  require("forge.views.harness.task_commands").toggle_write()
  local current = mock.host:take(command)
  old:reply({})
  eq(displayed_permission(state), "rx · change pending")
  current:reply({})
  eq(displayed_permission(state), "rx")
end

T["permission_marker_follows_access_configuration_until_reply"] = function()
  local state, mock = harness_view.open()
  state.access_abbreviation = "rxwx"
  require("forge.views.harness.model_settings").configure({ access = { read_access = "full", write_access = "off", sandbox = false } })
  eq(displayed_permission(state), "rxwx · change pending")
  mock.host:publish("session_configured", { snapshot = {
    session = state.session, access_abbreviation = "rx",
  } }, state.session.id)
  eq(displayed_permission(state), "rx · change pending")
  mock.configuration_request[1]:reply({})
  eq(displayed_permission(state), "rx")
end

T["winbar_speed_highlights_stop_at_model_name"] = function()
  local state = harness_view.open()
  state.session.access = { sandbox = true }
  state.check_editing = false
  state.access_abbreviation, state.session.approval_mode = "rxw", "ask"
  state.session.effort = "high"
  require("forge.infra.highlights").setup()
  assert(vim.api.nvim_get_hl(0, { name = "ForgeStatusLabel", link = false }).fg == 0xc0c0c0)
  assert(vim.deep_equal(vim.api.nvim_get_hl(0, { name = "ForgeHarnessUltrafast", link = false }),
    vim.api.nvim_get_hl(0, { name = "ForgeHarnessYoloIndicator", link = false })),
    "Ultrafast must use the same neon red as YOLO")
  for _, speed in ipairs({
    { tier = "default", text = "mock high", icon = nil },
    { tier = "fast", text = "󱐌 mock high", icon = "󱐌", group = "ForgeStatusLabel" },
    { tier = "ultrafast", text = "󱐋 mock high", icon = "󱐋", group = "ForgeHarnessUltrafast" },
  }) do
    state.session.service_tier = speed.tier
    require("forge.views.harness.winbar").refresh()
    local winbar = vim.wo[state.transcript_win].winbar
    local displayed = vim.api.nvim_eval_statusline(winbar, { use_winbar = true, maxwidth = 200 }).str
    assert(displayed:find("sandbox · " .. speed.text, 1, true), displayed)
    assert(not displayed:find(" · Main", 1, true), "main agent label remains in the winbar")
    assert(not displayed:find("+", 1, true), "legacy speed marker remains")
    if speed.icon then
      assert(winbar:find("%#" .. speed.group .. "#" .. speed.icon .. "%*", 1, true), winbar)
      assert(winbar:find("%#ForgeStatusLabel# mock high%*", 1, true), "speed color leaked into model text")
    else
      assert(not displayed:find("󱐌", 1, true) and not displayed:find("󱐋", 1, true))
    end
  end
end

T["configuration_error_appears_in_winbar"] = function()
  local state = harness_view.open()
  state.configuration_error = "fixture rejected"
  require("forge.views.harness.winbar").refresh()
  assert(vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str:find("Settings rejected: fixture rejected", 1, true),
    "configuration failure was hidden")
end

T["session_name_stays_in_tab_and_sandbox_status_in_winbar"] = function()
  local state = harness_view.open()
  state.session.access = { sandbox = true }
  state.check_editing = false
  state.access_abbreviation, state.session.approval_mode = "rxw", "ask"
  state.session.name = "Parser 100%"
  require("forge.views.harness.winbar").refresh()
  local title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  assert(title:find("rxw · sandbox · mock", 1, true), "winbar lost access, sandbox order, or model")
  assert(not title:find("Mock CLI", 1, true), "winbar still shows the CLI provider")
  assert(not title:find("Parser 100%", 1, true), "session name remains in top bar")
  assert(title:find(" · sandbox · ", 1, true), "sandbox indicator missing from top bar")
  state.session.access = { sandbox = false }
  require("forge.views.harness.winbar").refresh()
  title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  assert(not title:find("sandbox", 1, true), "disabled sandbox remains in top bar")
  local tab_title = vim.api.nvim_eval_statusline(vim.o.tabline,
    { use_tabline = true, maxwidth = 200 }).str
  assert(tab_title:find("ai:Parser 100%", 1, true), "prefixed session name missing from tab")
  state.session.name = "é123456789012345extra"
  require("forge.views.harness.winbar").refresh()
  tab_title = vim.api.nvim_eval_statusline(vim.o.tabline,
    { use_tabline = true, maxwidth = 200 }).str
  assert(tab_title:find("ai:é123456789012345 ", 1, true), "tab must show only the first 16 session-name characters")
end

local function naming_session()
  local state, mock = harness_view.open()
  local client, rpc = require("forge.client"), require("forge.rpc")
  local host, pending = mock.host, {}
  stub(client, "provider_map", function() return { mock = {}, utility = {} } end)
  local generation = require("forge.integrations.text_generation")
  stub(generation, "load_config", function(callback, selection)
    callback(generation.resolve_config(selection))
  end)
  host:handle(rpc.utility_settings, function(request)
    request:reply({ revision = 1, settings = { provider = "utility", models = {
      utility = { model = "small", thinking = "low", service_tier = "fast" },
    } } })
  end)
  local document = host.routes[rpc.method_name(rpc.active.document)]
  host:handle(rpc.active.document, function(request)
    if request.spec.params.operation ~= "session_name" then return document(request) end
    pending[#pending + 1] = request
  end)
  host:handle(rpc.active.rename, function(request)
    local params = request.spec.params
    request:reply({ name = params.name })
  end)
  local function start(id)
    host:publish("provider_event", { kind = "turn_started", data = { scope = { exchange_id = id } } }, state.session.id)
  end
  return state, start, pending, host
end

local function expect_session_tab(name)
  local tabs = vim.api.nvim_eval_statusline(vim.o.tabline, { use_tabline = true, maxwidth = 200 }).str
  eq(tabs:find("ai:" .. name, 1, true) ~= nil, true, { fail_reason = tabs })
end

T["session_name_replaces_inherited_fork_name_once"] = function()
  local state, start, pending = naming_session()
  state.session.name = "RepoOverview"
  state.pending_fork_rename = state.session.name
  start("12")
  eq(state.pending_fork_rename, nil)
  eq(state.session.name, "RepoOverview")
  eq(#pending, 1)
  eq(pending[1].spec.params.opening_exchange_id, "12")
  pending[1]:reply({ text = "ForkDivider" })
  expect_session_tab("ForkDivider")
  start("13")
  eq(#pending, 1)
end

T["session_name_leaves_named_sessions_without_pending_fork_alone"] = function()
  local state, start, pending = naming_session()
  state.session.name = "RepoOverview"
  start("12")
  eq(#pending, 0)
end

T["session_name_uses_utility_for_opening_then_full_conversation"] = function()
  local state, start, pending = naming_session()
  start("12")
  start("12")
  start("13")
  eq(#pending, 1)
  eq(pending[1].spec.params.opening_exchange_id, "12")
  expect_session_tab("[new]")
  pending[1]:reply({ text = "OpeningTopic" })
  expect_session_tab("OpeningTopic")
  buffer.set(state.composer_buf, { "/rename" })
  require("forge.views.harness.commands").submit()
  eq(pending[2].spec.params.opening_exchange_id, nil)
  local generation = pending[2].spec.params.generation
  eq(generation, pending[1].spec.params.generation)
  eq({ generation.provider.kind, generation.model, generation.reasoning_effort, generation.service_tier },
    { "utility", "small", "low", "fast" })
  pending[2]:reply({ text = "CurrentTopic" })
  expect_session_tab("CurrentTopic")
end

T["session_name_manual_title_wins_over_late_automatic_result"] = function()
  local state, start, pending = naming_session()
  start("12")
  buffer.set(state.composer_buf, { "/r Chosen name" })
  require("forge.views.harness.commands").submit()
  pending[1]:reply({ text = "LateTitle" })
  expect_session_tab("Chosen name")
end

T["session_name_undo_replaces_the_pending_opening"] = function()
  local state, start, pending, host = naming_session()
  start("12")
  host:publish("interaction_rolled_back", { id = "12" }, state.session.id)
  start("13")
  pending[1]:reply({ text = "RemovedTopic" })
  expect_session_tab("[new]")
  pending[2]:reply({ text = "NewTopic" })
  expect_session_tab("NewTopic")
end

T["queue_updates_preserve_composer_and_transcript_view"] = function()
  local state, mock = harness_view.open()
  local activity_fixture = dofile("nvim/plugins/forge/tests/support/activity.lua")
  activity_fixture.set_busy(state, true)
  local long_timeline = { "Native transcript" }
  for index = 1, vim.api.nvim_win_get_height(state.transcript_win) + 80 do
    long_timeline[#long_timeline + 1] = "Earlier response " .. index
  end
  local transcript = state.transcript_view.transcript
  assert(require("forge.buffer").apply_snapshot(transcript, {
    document = transcript.document, revision = transcript.revision + 1,
    block = { { id = "body", text = long_timeline,
      metadata = { target = {}, decoration = {}, editable_region = {} } } },
  }).kind == "Applied")
  vim.api.nvim_set_current_win(state.composer_win)
  state.transcript_view.follow_tail()
  local staging_cursor = vim.api.nvim_win_get_cursor(state.transcript_win)
  local composer_height = vim.api.nvim_win_get_height(state.composer_win)
  local queue_namespace = vim.api.nvim_create_namespace("ForgeHarnessQueue")
  mock.publish_status({ "Steering active turn", "steering update", "Queued follow-up inputs", "queued follow-up" })
  wait_until(function() return mock.status_has("queued follow-up") end, "pending rows did not appear in status")
  assert(#vim.api.nvim_buf_get_extmarks(state.composer_buf, queue_namespace, 0, -1, {}) == 0,
    "pending status rows entered the editable composer")
  assert(vim.api.nvim_win_get_height(state.composer_win) == composer_height,
    "refreshing status resized the composer")
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(state.transcript_win), staging_cursor),
    "passive queue refresh moved the transcript cursor")
  assert(vim.api.nvim_get_current_win() == state.composer_win,
    "passive queue refresh moved focus from the composer")
  vim.api.nvim_set_current_win(state.transcript_win)
  vim.api.nvim_win_set_cursor(state.transcript_win, { 1, 2 })
  vim.api.nvim_win_call(state.transcript_win, function() vim.cmd("normal! zt") end)
  local reading_view = vim.api.nvim_win_call(state.transcript_win, vim.fn.winsaveview)
  mock.publish_status({ "Queued follow-up inputs", "queue update while reading history" })
  wait_until(function() return mock.status_has("queue update while reading history") end,
    "queue refresh did not publish while reading history")
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(state.transcript_win), { 1, 2 }),
    "staging refresh displaced intentional transcript browsing")
  assert(vim.deep_equal(vim.api.nvim_win_call(state.transcript_win, vim.fn.winsaveview), reading_view),
    "staging refresh scrolled a history reader")
  assert(vim.api.nvim_get_current_win() == state.transcript_win,
    "staging refresh moved focus from the history reader")
  buffer.set(state.composer_buf, { "native draft" })
  mock.publish_status({ "Idle" })
  wait_until(function() return mock.status_has("Idle") and not mock.status_has("Queued follow-up inputs") end,
    "cleared messages remained in status")
  eq(vim.api.nvim_buf_line_count(state.transcript_buf), #long_timeline)
end

T["status_thought_updates_serialize_without_interrupting_work"] = function()
  local state, mock = harness_view.open()
  local activity_fixture = dofile("nvim/plugins/forge/tests/support/activity.lua")
  activity_fixture.set_busy(state, true)
  require("forge.views.harness.model_settings").configure({ status_thoughts = true })
  require("forge.views.harness.model_settings").configure({ status_thoughts = false })
  eq(#mock.status_thought_request, 1)
  eq(mock.status_thought_request[1].spec.params, { status_thoughts = true })
  mock.status_thought_request[1]:reply({ status_thoughts = true })
  assert(#mock.status_thought_request == 2 and #mock.goal_request == 0,
    "status thought configuration entered the task-transition path")
  eq(mock.status_thought_request[2].spec.params, { status_thoughts = false })
  mock.status_thought_request[2]:reply({ status_thoughts = false })
  assert(state.status_thoughts == false and require("forge.views.harness.activity").busy(state),
    "a superseded status thought response changed the preference or interrupted work")
end

T["queued session edits coalesce separately from display preferences"] = function()
  local _, mock = harness_view.open()
  local configure = require("forge.rpc").active.configure
  mock.host:defer(configure)
  require("forge.views.harness.model_settings").configure({ effort = "high" })
  require("forge.views.harness.model_settings").configure({ model = "spruce" })
  require("forge.views.harness.model_settings").configure({ model = "willow" })
  require("forge.views.harness.model_settings").configure({ status_thoughts = true })
  mock.host:take(configure):reply({})
  local session = mock.host:take(configure)
  eq(session.spec.params, { model = "willow" })
  session:reply({})
  local display = mock.host:take(configure)
  eq(display.spec.params, { status_thoughts = true })
  display:reply({})
end

T["runtime_model_prefers_live_catalog_over_saved_alias"] = function()
  local state, mock = harness_view.open()
  state.session.model, state.session.resolved_model = "default", nil
  mock.model_source = { { id = "auto", is_default = true } }
  mock.host:publish("provider_event", { kind = "runtime_resolved", data = {
    session_id = "editor-session", provider = "Mock CLI", model = vim.NIL,
  } }, "editor-session")
  assert(state.session.resolved_model == nil, "nullable native model became a truthy Lua sentinel")
  local title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar, { use_winbar = true, maxwidth = 200 }).str
  assert(title:find("No concrete model", 1, true) and not title:find("default", 1, true) and not title:find("vim.NIL", 1, true),
    "a routing-only catalog displayed a guessed model")
  state.session.model, state.session.model_label = "saved-alias", "Saved Alias 5"
  require("forge.views.harness.winbar").refresh()
  title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar, { use_winbar = true, maxwidth = 200 }).str
  assert(title:find("Saved Alias 5", 1, true) and not title:find("saved-alias", 1, true),
    "a session without a loaded catalog did not display its saved model label")
  state.session.model, state.session.model_label, state.session.effort = "default", nil, "default"
  mock.model_source = { { id = "resolved-model", label = "Live Model", is_default = true,
    reasoning = { "high" }, default_reasoning = "high" } }
  mock.host:publish("provider_event", { kind = "runtime_resolved", data = {
    session_id = "editor-session", provider = "Mock CLI", model = "resolved-model",
  } }, "editor-session")
  title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  MiniTest.expect.equality(title:find("Live Model high", 1, true) ~= nil, true, { fail_reason = title })
  state.session.model, state.session.model_label = "requested", "Requested Model"
  require("forge.views.harness.winbar").refresh()
  title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar, { use_winbar = true, maxwidth = 200 }).str
  eq(title:find("Requested Model", 1, true) ~= nil, true, { fail_reason = title })
  mock.host:publish("provider_event", { kind = "runtime_resolved", data = {
    session_id = "other-session", model = "wrong-model",
  } }, "editor-session")
  assert(state.session.resolved_model == "resolved-model", "foreign runtime replaced the active model")
end

T["provider diagnostics use the reported notification severity"] = function()
  local state, mock = harness_view.open()
  local notices = notify.capture({ notifications = true })
  for _, diagnostic in ipairs({
    { severity = "info", message = "Archive connection restored", level = vim.log.levels.INFO },
    { severity = "warning", message = "Archive was truncated", level = vim.log.levels.WARN },
    { severity = "error", message = "Archive selection needs input", level = vim.log.levels.ERROR },
  }) do
    mock.host:publish("provider_event", {
      kind = "error", text = diagnostic.message, data = { severity = diagnostic.severity },
    }, state.session.id)
    local notification = notices[#notices]
    eq({ notification.message, notification.level, notification.options },
      { diagnostic.message, diagnostic.level, "ForgeHarness" })
  end
  eq(#notices, 3)
end

T["provider pause appears beside the spinner and clears when work settles"] = function()
  local state, mock = harness_view.open()
  activity.set_busy(state, true)
  local view = state.transcript_view.status_view
  local snapshot = mock_client.recording("status-layout.json")
  snapshot.document, snapshot.revision = view.snapshot.document, view.snapshot.revision + 1
  view:publish(snapshot)
  local messages = mock_client.recording("turn-status.json")
  mock.host:publish("provider_event", messages[1], state.session.id)
  wait_until(function() return mock.status_has("Waiting for capacity") end, "pause did not appear")
  mock.host:publish("provider_event", messages[2], state.session.id)
  wait_until(function() return not mock.status_has("Waiting for capacity") end, "progress retained the pause")
  local explanation = "Waiting for the archive index"
  mock.host:publish("provider_event", { kind = "turn_status", text = "Waiting for the\narchive index" }, state.session.id)
  wait_until(function() return mock.status_has(explanation) end, "multi-line pause did not appear on one row")
  mock.host:publish("activity_changed", {
    activity = { phase = "idle", revision = state.activity.revision + 1 }, runtime_epoch = state.runtime_epoch,
  }, state.session.id)
  wait_until(function() return not mock.status_has(explanation) end, "settlement retained the pause")
end

T["task_policy_and_phase_follow_the_active_task"] = function()
  local state, mock = harness_view.open()
  local activity_fixture = dofile("nvim/plugins/forge/tests/support/activity.lua")
  activity_fixture.set_busy(state, true)
  state.recap = { text = "Old recap" }
  mock.host:publish("provider_event", { kind = "turn_started" }, "editor-session")
  assert(state.recap == nil and require("forge.views.harness.activity").busy(state), "provider continuation retained recap or changed busy state")
  require("forge.views.harness.winbar").refresh()
  assert(vim.wo[state.composer_win].winbar == "", "busy composer restored key hints")
  mock.host:publish("session_changed", { snapshot = { runtime_epoch = state.runtime_epoch, snapshot_revision = (state.snapshot_revision or 0) + 1, activity = state.activity,
    access_abbreviation = state.access_abbreviation, capability = state.capability,
    session = { id = "editor-session", provider = "mock", model = "mock", approval_mode = "ask",
      active_task = { revision = "execution", kind = "implement", phase = "implement", status = "running", execution = {
        title = "Implement the design", record = { state = "active", phase = "implement" } } } },
  } }, "editor-session")
  assert(require("forge.views.harness.activity").busy(state) and state.session.active_task.kind == "implement" and state.session.approval_mode == "ask")
  title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  assert(title:find(" · implement", 1, true), "implementation disappeared from the winbar")
  assert(not title:find("running", 1, true))
  state.access_abbreviation = "rxwx"
  for _, check_editing in ipairs({ false, true }) do
    state.check_editing = check_editing
    for _, enabled in ipairs({ true, false }) do
      state.session.active_task.auto_accept_plan = enabled
      require("forge.views.harness.winbar").refresh()
      local displayed = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
        { use_winbar = true, maxwidth = 200 }).str
      local policy_label = "rxwx" .. (check_editing and "ce" or "") .. (enabled and "pa" or "")
      assert(displayed:find(policy_label .. " · ", 1, true),
        "permission suffix did not follow authoritative task acceptance policy: " .. displayed)
      assert(not displayed:find("Auto-accept:", 1, true), "separate acceptance field remains in the winbar")
    end
  end
  state.access_abbreviation, state.check_editing = "rxw", false
  activity_fixture.set_busy(state, false)
  for _, status in ipairs({ "paused", "blocked" }) do
    state.session.active_task.execution.record.state = status
    state.session.active_task.status = status
    require("forge.views.harness.winbar").refresh()
    title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
      { use_winbar = true, maxwidth = 200 }).str
    assert(title:find("implement · " .. status, 1, true), "task suspension lost its phase")
  end
  state.session.active_task = nil
  require("forge.views.harness.winbar").refresh()
  assert(not vim.wo[state.transcript_win].winbar:find("rxwpa", 1, true),
    "clearing the task retained its acceptance indicator")
end

T["planning_winbar_includes_artifacts_and_acceptance_policy"] = function()
  local state = harness_view.open()
  state.access_abbreviation, state.check_editing = "rxw", false
  state.artifact = { { id = "first" }, { id = "second" } }
  state.session.active_task = { kind = "plan", phase = "draft", status = "running", auto_accept_plan = true,
    plan = { paused = false, artifact = { title = "Plan fixture", state = "generating" } } }
  require("forge.views.harness.winbar").refresh()
  local planning_status = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  assert(planning_status:find("rxwpa · ", 1, true) and planning_status:find(" · plan", 1, true),
    "plan lost its task type or permission suffix")
  assert(planning_status:find("plan · draft", 1, true), "planning phase disappeared from the winbar")
  assert(planning_status:find("2 artifacts", 1, true), "artifact count disappeared from the winbar")
  local planning_winbar = vim.wo[state.transcript_win].winbar
  assert(planning_winbar:find("2 artifacts", 1, true) > planning_winbar:find("%=", 1, true),
    "artifact count remained in the left-aligned status")
end

T["context_usage_survives_exchange_speed_changes"] = function()
  local state, mock = harness_view.open()
  mock.host:publish("provider_event", { kind = "context_usage", data = { used = 68000, size = 272000,
    remaining_percent = 75 } }, "editor-session")
  require("forge.views.harness.winbar").refresh()
  local context_winbar = vim.wo[state.transcript_win].winbar
  assert(context_winbar:find("272K", 1, true) > context_winbar:find("%=", 1, true))
  assert(vim.api.nvim_eval_statusline(context_winbar, { use_winbar = true, maxwidth = 200 }).str
    :find("75% free · 272K", 1, true), "right winbar did not show free context and capacity")
  state.show_token_usage, mock.exchange_speed = false, "42 tps"
  state.transcript_view.sync()
  local function displayed_winbar()
    return vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
      { use_winbar = true, maxwidth = 300 }).str
  end
  wait_until(function() return displayed_winbar():find("42 tps · 75% free", 1, true) end,
    "timeline usage toggle hid winbar speed")
  mock.exchange_speed = nil
  state.transcript_view.sync()
  wait_until(function() return not displayed_winbar():find("42 tps", 1, true) end, "stale exchange speed")
end

T["manual compaction reaches the current provider"] = function()
  local state, mock = harness_view.open()
  local compact = require("forge.rpc").active.compact
  mock.host:defer(compact)
  state.capability = { native_compact = true }

  buffer.set(state.composer_buf, { "/compact" })
  require("forge.views.harness.commands").submit()

  local request = mock.host:take(compact)
  eq(request.spec.session_id, state.session.id)
  eq(buffer.text(state.composer_buf), "")
  request:reply({ outcome = "compacted", result = { compaction = "native", disposition = { disposition = "committed" } } })
end

T["prompt_navigation_targets_only_the_secondary_view"] = function()
  local state, mock = harness_view.open()
  local original_window = state.transcript_win
  vim.api.nvim_set_current_win(original_window)
  vim.cmd("vsplit")
  local secondary = vim.api.nvim_get_current_win()
  state.transcript_view.refresh_views()
  wait_until(function() return state.transcript_view.views[secondary] ~= nil end, "secondary window did not become a Harness view")
  assert(vim.wo[secondary].breakindent and vim.wo[secondary].breakindentopt
    == require("forge.views.harness.layout").transcript_wrapping.options,
    "secondary Harness view did not retain continuation indentation")
  vim.api.nvim_win_set_cursor(original_window, { 1, 3 })
  vim.api.nvim_win_set_cursor(secondary, { 1, 5 })
  require("forge.views.harness.timeline_actions").jump_prompt(1)
  wait_until(function() return mock.navigated ~= nil and vim.api.nvim_win_get_cursor(secondary)[2] == 0 end, "prompt navigation did not move the secondary view")
  assert(mock.navigated.view == state.transcript_view.views[secondary].id)
  assert(vim.api.nvim_win_get_cursor(original_window)[2] == 3, "secondary navigation moved the initiating window")
  vim.api.nvim_win_close(original_window, true)
  wait_until(function() return state.transcript_view.views[original_window] == nil end, "closed window remained a Harness view")
  assert(not state.transcript_view.closed and state.transcript_view.views[secondary])
end

T["rejected_submission_preserves_newer_draft_and_retry_identity"] = function()
  local state, mock = harness_view.open()
  local activity_fixture = dofile("nvim/plugins/forge/tests/support/activity.lua")
  local sync_before_submission = mock.sync_count
  activity_fixture.set_busy(state, false)
  state.status = { kind = "idle" }
  vim.api.nvim_set_current_win(state.composer_win)
  mock.suggestions_visible = true
  require("forge.views.harness.commands").submit()
  assert(not mock.suggestions_visible, "native submission retained suggestions for the consumed draft")
  assert(mock.submitted and mock.submitted.action.kind == "submit" and mock.submitted.action.message.text == "native draft")
  assert(#state.queue == 0 and #state.pending_steer == 0 and #state.pending_submit == 1,
    "idle Ctrl-S entered a queue instead of submitting directly")
  assert(require("forge.views.harness").provider_switch_refusal() ~= nil,
    "direct submission lost the pending-input provider-switch guard")
  wait_until(function() return mock.sync_count > sync_before_submission end,
    "submission did not refresh the native transcript", { timeout_ms = 2500 })
  assert(not mock.status_has("native draft"), "idle submission flashed in status")
  assert(buffer.line(state.composer_buf, 1) == "")
  -- Newer typing holds the composer, so the rejected prompt stays as a failed row to retry.
  buffer.set(state.composer_buf, { "newer unsent draft" })
  mock.submission:reply({ operation_id = mock.submitted.id, revision = state.input.revision + 1,
    suspended = false, upsert = {}, removed = {}, error = "simulated admission failure" })
  assert(#state.input.drafts == 1, "failed input draft was not retained")
  eq(buffer.find_row(state.transcript_buf, "native draft"), nil)
  assert(buffer.line(state.composer_buf, 1) == "newer unsent draft")
  local input_state = require("forge.views.harness.input_state")
  local failed_id = state.input.drafts[1].id
  keymap.invoke("<M-r>", { mode = "i" })
  assert(mock.submitted.action.message.id == failed_id, "retry shortcut changed message identity")
  assert(buffer.line(state.composer_buf, 1) == "newer unsent draft",
    "retry shortcut overwrote newer typing")
  mock.submission:reply({ operation_id = mock.submitted.id, revision = state.input.revision + 1,
    suspended = false, upsert = {}, removed = {}, error = "still rejected" })
  input_state.discard_rejected(state, state.input.drafts[1].id)
end

T["restarting_host_keeps_draft_local"] = function()
  local state, mock = harness_view.open()
  buffer.set(state.composer_buf, { "" })
  vim.api.nvim_buf_set_text(state.composer_buf, 0, 0, 0, 0, { "draft after host collection" })
  local old_window, old_buffer = state.transcript_win, state.transcript_buf
  mock.host.generation = 2
  require("forge.views.harness.session_navigation").activate({ session = state.session }, { state = state })
  eq(vim.api.nvim_win_get_buf(old_window), old_buffer)
  wait_until(function() return state.transcript_view and state.transcript_view.ready and state.transcript_view.host_generation == 2 end, "presentation did not reopen on the new host generation")
  assert(mock.initial[2].initial == nil, "new host received an unsent draft")
  assert(buffer.line(state.composer_buf, 1) == "draft after host collection")
end

T["cancel_waits_for_owner_idle_event"] = function()
  local state, mock = harness_view.open()
  local activity_fixture = dofile("nvim/plugins/forge/tests/support/activity.lua")
  activity_fixture.set_busy(state, true)
  require("forge.views.harness.turn_control").cancel_turn()
  assert(mock.cancellation and require("forge.views.harness.activity").busy(state), "cancellation cleared busy state before settlement")
  mock.cancellation:reply({})
  assert(require("forge.views.harness.activity").busy(state), "command reply manufactured idle activity")
  mock.host:publish("activity_changed", { runtime_epoch = state.runtime_epoch,
    activity = { revision = (state.activity and state.activity.revision or 0) + 1, phase = "idle" } }, "editor-session")
  assert(not require("forge.views.harness.activity").busy(state), "owner idle event did not settle cancellation")
end

T["composer_and_transcript_bind_only_their_own_actions"] = function()
  local state = harness_view.open()
  local composer = { buffer = state.composer_buf }
  local transcript = { buffer = state.transcript_buf }
  for _, key in ipairs({ "<C-s>", "<C-q>", "<M-r>", "<M-s>", "<M-t>" }) do
    eq(keymap.get(key, composer).buffer, 1)
    eq(keymap.find(key, transcript), nil)
  end
  for _, key in ipairs({ "<leader>c", "<leader>v", "<leader>x" }) do
    eq(keymap.get(key, transcript).buffer, 1)
    eq(keymap.find(key, composer), nil)
  end
  for _, pane in ipairs({ composer, transcript }) do
    eq(keymap.find("<leader>r", pane), nil)
    eq(keymap.get("<leader>s", pane).buffer, 1)
    eq(keymap.get("<leader>l", pane).buffer, 1)
  end
end

T["composer_submit_and_stop_keep_keypress_order"] = function()
  local state, mock = harness_view.open()
  vim.api.nvim_set_current_win(state.composer_win)
  keymap.invoke("<C-s>")
  keymap.invoke("<C-c>")
  wait_until(function() return #mock.input_requests >= 2 end, "Submit and Stop did not reach the host")
  local first, stop = unpack(mock.input_requests)
  eq({ first.method, stop.method }, { "session.active.input.apply", "session.active.turn.cancel" })
  eq(first.params.action.message.text, "native draft")
  eq(first.params.after_control, nil)

  buffer.set(state.composer_buf, { "Continue after Stop" })
  keymap.invoke("<C-s>")
  wait_until(function() return #mock.input_requests == 3 end, "The later submit did not reach the host")
  local next_request = mock.input_requests[3]
  eq(next_request.params.action.message.text, "Continue after Stop")
  eq(next_request.params.after_control, stop.params.operation_id)
end

T["report_command_submits_type_specific_instructions_and_keeps_the_authored_draft"] = function()
  local state, mock = harness_view.open()
  local command = "/report feat Keep frequently used sessions at the top"
  buffer.set(state.composer_buf, { command })
  keymap.invoke("<C-s>", { window = state.composer_win })
  wait_until(function() return mock.submitted ~= nil end, "report prompt did not reach Harness")
  local message = mock.submitted.action.message
  eq(message.authored.text, command)
  eq(message.purpose, { kind = "user" })
  eq(message.text:find('report_create with kind "feat"', 1, true) ~= nil, true)
  eq(message.text:match("[^\n]+$"), "Keep frequently used sessions at the top")
end

T["initial_prompt_records_history_only_through_input_admission"] = function()
  local state, mock = harness_view.open()
  local rpc = require("forge.rpc")
  buffer.set(state.composer_buf, { "" })
  require("forge.views.harness.open_view").submit_initial_prompt(state, "Count pears")
  wait_until(function() return mock.submission end, "opening prompt did not reach Harness")
  mock.host:expect_no_request(rpc.active.prompt_history_record)
end

T["prompt_recall_waits_for_input_admission"] = function()
  local state, mock = harness_view.open()
  local rpc = require("forge.rpc")
  mock.host:defer(rpc.session.prompt_history_recall)
  keymap.invoke("<C-s>", { window = state.composer_win })
  wait_until(function() return mock.submission end, "prompt did not reach Harness")
  require("forge.views.harness.prompt_history").previous()
  mock.host:expect_no_request(rpc.session.prompt_history_recall)
  mock.host:expect_no_request(rpc.active.prompt_history_record)

  mock.submission:reply({ operation_id = mock.submitted.id, revision = state.input.revision + 1, removed = {}, upsert = {} })
  mock.host:take(rpc.session.prompt_history_recall):reply({
    entry = { cursor = "301", draft = { text = "native draft", attachments = {} } },
  })
  eq(buffer.text(state.composer_buf), "native draft")
end

T["detach_command_ignores_attached_labels"] = function()
  local state = harness_view.open()
  local picker = require("forge.views.picker")
  local attachment = require("forge.shared.prompt.attachment")
  buffer.set(state.composer_buf, { "/detach", "" })
  attachment.restore(state.composer_buf, { "C:/photo.png" })
  require("forge.views.harness.commands").submit()
  wait_until(function() return picker.is_open() end, "detach did not open the file picker")
  keymap.invoke("<CR>", { buffer = picker._state_for_test().buf })
  eq(attachment.capture(state.composer_buf), { text = "", attachments = {} })
end

T["composer_sends_mixed_attachments_in_text_order_after_deletion"] = function()
  local state, mock = harness_view.open()
  local attachment = require("forge.shared.prompt.attachment")
  local composer = state.composer_buf
  local paths = { "C:/first.png", "C:/notes.txt", "C:/second.png" }
  buffer.set(composer, { "λ ", "Compare  against " })
  attachment.insert(composer, paths, {
    { offset = #"λ " }, { offset = #"λ \nCompare " }, { offset = #"λ \nCompare  against " },
  })
  vim.api.nvim_buf_set_text(composer, 0, #"λ ", 0, #"λ [Image #1]", {})
  require("forge.views.harness.commands").submit()
  wait_until(function() return mock.submitted ~= nil end, "prompt did not reach the host")
  local message = mock.submitted.action.message
  eq(message.text, "λ \nCompare [File #1] against [Image #1]")
  eq(message.attachments, { paths[2], paths[3] })
end

T["stop_restores_drafts_and_attachments_before_newer_typing"] = function()
  local state, mock = harness_view.open()
  local attachments = require("forge.shared.prompt.attachment")
  keymap.invoke("<C-c>", { window = state.composer_win })
  wait_until(function() return mock.cancellation ~= nil end, "Stop did not reach the host")
  buffer.set(state.composer_buf, { "typed later" })
  attachments.restore(state.composer_buf, { "C:/new.txt" })
  vim.api.nvim_win_set_cursor(state.composer_win, { 1, 5 })
  mock.cancellation:reply({ input_control_revision = 6, restored_drafts = {
    { text = "λ first", attachments = { "C:/old.txt" } },
    { text = "queued next", attachments = {} },
  }, restored_draft_ids = { { id = "returned-first", revision = 1 }, { id = "returned-next", revision = 2 } } })

  local draft = attachments.capture(state.composer_buf)
  eq(draft.text, "λ first[File #1]\n\nqueued next\n\ntyped later[File #2]")
  eq(draft.attachments, { "C:/old.txt", "C:/new.txt" })
  eq(vim.api.nvim_win_get_cursor(state.composer_win), { 5, 5 })
  local first, second = mock.input_requests[2].params, mock.input_requests[3].params
  eq({ first.control_revision, first.action, second.action },
    { 6, { kind = "remove", id = "returned-first", revision = 1 },
      { kind = "remove", id = "returned-next", revision = 2 } })
end

T["sending_a_queued_prompt_keeps_its_open_edit_as_a_draft"] = function()
  local state, mock = harness_view.open()
  local notices = notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  local queued = { id = "queued", revision = 1, text = "queued prompt", ["delivery"] = "queued", can_steer = false }
  mock.host:publish("input_changed", { revision = state.input.revision + 1, removed = {}, upsert = { queued } }, state.session.id)
  keymap.invoke("<M-s>", { window = state.composer_win })
  wait_until(function() return buffer.text(state.composer_buf) == queued.text end, "The queued prompt did not open")
  eq(mock.submitted.action.kind, "reserve")
  buffer.set(state.composer_buf, { "changed while sending" })

  queued = vim.tbl_extend("force", queued, { revision = 2, ["delivery"] = "delivering", route = "turn" })
  mock.host:publish("input_changed", { revision = state.input.revision + 1, removed = {}, upsert = { queued } }, state.session.id)
  wait_until(function() return #notices > 0 end, "The composer did not recover the overtaken edit")
  eq(buffer.text(state.composer_buf), "changed while sending")
  eq(notices:messages()[1],
    "The queued message was sent before the edit took hold. Your changed text is now a normal draft. Press Up to recall your earlier draft.")
end

T["native timeline selection keeps the parent exchange when names repeat"] = function()
  local state = harness_view.open()
  local catalog = require("forge.views.harness.agent_catalog")
  local children = {
    { id = "native-agent:blue", nickname = "atlas", parent_exchange = "12", state = "completed" },
    { id = "native-agent:gold", nickname = "atlas", parent_exchange = "19", state = "incomplete" },
  }
  catalog.replace(state, { children = children })
  eq(#catalog.list(state, false), 2)
  local match, reason = catalog.resolve(state, "atlas")
  assert(not match and reason:find("Multiple child agents", 1, true))
  local selection
  state.transcript_view.select_agent = function(id, settled, _, exchange)
    selection = { id, exchange }
    settled(nil)
  end
  require("forge.views.harness.timeline_actions").select_agent(children[2].id)
  eq(selection, { children[2].id, "19" })
  require("forge.views.harness.timeline_actions").select_agent("main")
  eq(selection, {})
  -- A provider label that resembles a picker ID must not shadow the exact destination.
  children[1].nickname = children[2].id
  catalog.replace(state, { children = children })
  require("forge.views.harness.timeline_actions").select_agent(children[2].id)
  eq(selection, { children[2].id, "19" })
end

T["inspecting a child preserves drafts and routes native approval cancellation"] = function()
  local state, mock = harness_view.open()
  local rpc = require("forge.rpc")
  local activity_fixture = dofile("nvim/plugins/forge/tests/support/activity.lua")
  local approval_view = require("forge.views.harness.approval")
  local permission = command_permission()
  local child_request = {}
  mock.host:defer(rpc.active.state_get)
  local function capture(request) child_request[#child_request + 1] = request.spec end
  mock.host:handle(rpc.active.approval_resolve, capture)
  mock.host:handle(rpc.active.turn_cancel, capture)
  activity_fixture.set_busy(state, true)
  state.capability = { native_steer = true }
  state.selected_agent_run_id = "child"
  state.agent = { children = { { id = "child", nickname = "parser-review", parent_exchange = "12",
    state = "running", created_at_ms = 1 } } }
  buffer.set(state.composer_buf, { "" })
  require("forge.views.harness.turn_control").cancel_turn()
  buffer.set(state.composer_buf, { "unsent draft" })
  require("forge.views.harness.commands").steer_submit()
  eq(buffer.text(state.composer_buf), "unsent draft")
  eq(#child_request, 0)
  mock.host:respond(rpc.active.agent_history_list, { children = {} })
  require("forge.views.harness.timeline_actions").open_agent_picker()
  local picker = require("forge.views.picker")
  local picker_state = require("forge.views.picker.state")
  local picker_instance = picker._state_for_test()
  assert(picker_state.selected_option(picker_instance.state,picker_instance.spec).value.child.id == "child")
  local updated_agent = vim.deepcopy(state.agent)
  updated_agent.children[1].state = "completed"
  mock.host:publish("provider_event", {kind="agent_updated",data=updated_agent},"editor-session")
  picker_instance = picker._state_for_test()
  local selected = picker_state.selected_option(picker_instance.state,picker_instance.spec)
  assert(selected.value.child.id == "child" and selected.detail == "Completed",
    "live agent events must refresh the state without changing selection")
  picker.close(true)
  local child_permission = vim.deepcopy(permission)
  child_permission.request_id = "child-approval"
  child_permission.execution_kind = "native_observed"
  child_permission.provider = "Fixture Alpha"
  child_permission.execution_owner = {session_id="editor-session",agent_id="child"}
  state.selected_agent_run_id = "different-child"
  mock.host:publish("provider_event", {kind="approval_requested",data=child_permission},"editor-session")
  wait_until(approval_view.is_open, "child approval did not open")
  picker_instance = picker._state_for_test()
  local approval_page = picker_state.page(picker_instance.state,picker_instance.spec)
  eq(approval_page.title, "Review Permission · Session " .. (state.session.name or state.session.id)
    .. " · Agent parser-review · Fixture Alpha", { fail_reason = "approval must identify its requesting child" })
  local interrupt_key = require("forge.shared.keymap_setup").view_keys_for("harness","cancel")[1]
  keymap.invoke(interrupt_key)
  eq(child_request[#child_request].params.approval_id, "child-approval")
  eq(child_request[#child_request].params.answer_list[1].choice_id, "cancel")
  mock.host:publish("provider_event", {kind="approval_cancelled",data={request_id=child_permission.request_id}},"editor-session")
  local root_permission = vim.deepcopy(permission)
  root_permission.request_id = "root-approval"
  root_permission.execution_owner = {session_id="editor-session",agent_id="editor-session:agent:primary"}
  mock.host:publish("provider_event", {kind="approval_requested",data=root_permission},"editor-session")
  wait_until(approval_view.is_open, "root approval did not open")
  keymap.invoke(interrupt_key)
  assert(child_request[#child_request].method == "session.active.turn.cancel",
    "root approval interruption must remain root-owned while a child is selected")
  mock.host:publish("provider_event", {kind="approval_cancelled",data={request_id=root_permission.request_id}},"editor-session")
end

T["configuration_events_apply_sandbox_override_before_reply"] = function()
  local state, mock = harness_view.open()
  state.sandbox_override = false
  for _, enabled in ipairs({true,false}) do
    local applied
    require("forge.views.harness.model_settings").configure({ sandbox_override = { value = enabled } }, function(result) applied = result end)
    local request = mock.configuration_request[#mock.configuration_request]
    assert(applied == nil and state.sandbox_override ~= enabled, "unacknowledged command changed the sandbox override")
    local revision = (state.snapshot_revision or 0) + 1
    local committed = { session=vim.deepcopy(state.session), runtime_epoch=state.runtime_epoch,
      snapshot_revision=revision, sandbox_override=enabled, capability=state.capability }
    mock.host:publish("session_configured", {snapshot=committed},"editor-session")
    assert(state.sandbox_override == enabled and applied == nil, "configuration event did not update the sandbox override")
    local stale = vim.deepcopy(committed)
    stale.snapshot_revision, stale.sandbox_override = revision - 1, not enabled
    mock.host:publish("session_configured", {snapshot=stale},"editor-session")
    assert(state.sandbox_override == enabled, "stale configuration replaced the sandbox override")
    request:reply({})
    assert(applied == true, "configuration command did not notify its waiter")
  end
end

local function busy_composer()
  local state, mock = harness_view.open()
  local activity_fixture = dofile("nvim/plugins/forge/tests/support/activity.lua")
  require("forge.views.harness.pane_lock").release(state)
  state.transcript_view.close()
  state.transcript_view = nil
  state.composer_buf = buffer.scratch()
  state.composer_win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(state.composer_win, state.composer_buf)
  activity_fixture.set_busy(state, true)
  state.queue = { "keep queued work" }
  return state, mock
end

T["queue_key_enqueues_a_follow_up_while_waiting"] = function()
  local state, mock = busy_composer()
  state.selected_agent_run_id = "child"
  state.queue = {}
  buffer.set(state.composer_buf, { "explicit follow-up" })
  require("forge.views.harness.commands").bind(state)
  keymap.invoke("<C-q>", { mode = "i" })
  -- The queue key acts one scheduled step later, after any paste that preceded it.
  wait_until(function() return mock.submitted ~= nil end, "queue key did not act", { timeout_ms = 1000 })
  local queued = assert(mock.submitted).action.message
  eq({ queued.text, queued.can_steer }, { "explicit follow-up", false })
  eq(state.queue, {})
  assert(buffer.line(state.composer_buf, 1) == "")
  assert(keymap.get("<C-s>", { mode = "i" }).desc == "Submit the composer")
end

T["goal_commands_bypass_queued_work"] = function()
  local state, mock = busy_composer()
  for _, command in ipairs({ "pause", "clear" }) do
    buffer.set(state.composer_buf, { "/goal " .. command })
    require("forge.views.harness.commands").submit()
    assert(mock.goal_request[#mock.goal_request] and mock.goal_request[#mock.goal_request].spec.method == "session.active.command.apply"
      and mock.goal_request[#mock.goal_request].spec.params.action == command,
      "goal control was queued behind active work")
    assert(#state.queue == 1 and state.queue[1] == "keep queued work")
    assert(require("forge.views.harness.activity").busy(state), "goal control cleared the running turn state")
    mock.goal_request[#mock.goal_request]:reply({ state = "accepted" })
    assert(require("forge.views.harness.activity").busy(state), "goal acknowledgement cleared the running turn state")
  end
end

T["permissions command opens while a turn is running"] = function()
  local state = busy_composer()
  local picker = require("forge.views.picker")
  MiniTest.finally(picker.close)
  buffer.set(state.composer_buf, { "/permissions" })
  require("forge.views.harness.commands").submit()
  eq(picker.is_open("harness-permissions"), true)
  eq(buffer.line(state.composer_buf, 1), "")
  eq(state.queue, { "keep queued work" })
end

T["session permissions reset a disabled sandbox override"] = function()
  local picker = require("forge.views.picker")
  stub(picker, "focus_taking_settle_ms", nil)
  local window = vim.api.nvim_get_current_win()
  local state = { session = { id = "fixture", provider = "fixture_alpha", access = { sandbox = false } },
    capability = { os_sandbox = true }, sandbox_override = false }
  local edits = {}
  MiniTest.finally(picker.close)
  require("forge.views.harness.permissions").open({
    state = state, host = { window_list = { window }, control_win = window }, current = function() return true end,
    sandbox_override = function(value, complete)
      edits[#edits + 1] = { value = value }
      state.sandbox_override = nil
      state.session.access.sandbox = true
      complete(true)
    end,
    refresh = function(complete) complete({ session = state.session }) end,
  })
  local instance = picker._state_for_test()
  local rows = instance.spec.page_list[1].option_list
  eq(vim.tbl_map(function(row) return row.id end, rows),
    { "read", "write", "approval", "check_editing", "tui_test", "sandbox", "config" })
  local sandbox_index = 6
  for _ = 2, sandbox_index do
    keymap.invoke("<Down>", { buffer = instance.buf })
  end
  keymap.invoke("J", { buffer = instance.buf })
  eq(edits, { {} })
  rows = picker._state_for_test().spec.page_list[1].option_list
  eq(rows[sandbox_index].fields[1].value, true)
  assert(rows[sandbox_index].fields[1].description:find("Inherited default.", 1, true))
end

T["agents_command_routes_without_queueing_a_prompt"] = function()
  local state = busy_composer()
  local profiles = require("forge.views.harness.subagent_profiles")
  local routed = {}
  profiles.open = function(selected_state, _, profile) assert(selected_state == state) routed = { "edit", profile } end
  require("forge.views.harness.timeline_actions").open_agent_picker = function() routed = { "agents" } end
  require("forge.views.harness.timeline_actions").select_agent = function(name) routed = { "select", name } end
  state.selected_agent_run_id = "child"
  for _, command in ipairs({
    { "/agents edit", { "edit" } },
    { "/agents edit reviewer", { "edit", "reviewer" } },
    { "/agents", { "agents" } },
    { "/agents main", { "select", "main" } },
  }) do
    buffer.set(state.composer_buf, { command[1] })
    require("forge.views.harness.commands").submit()
    assert(vim.deep_equal(routed, command[2]), "incorrect route for " .. command[1])
    assert(buffer.line(state.composer_buf, 1) == "")
    assert(#state.queue == 1 and state.queue[1] == "keep queued work", "agent command was queued as a prompt")
  end
  for _, text in ipairs({ "/agent edit", "/agent edit reviewer" }) do
    routed = {}
    buffer.set(state.composer_buf, { text })
    require("forge.views.harness.commands").submit()
    assert(vim.tbl_isempty(routed), "singular agent command must not route")
    assert(buffer.line(state.composer_buf, 1) == text)
    assert(#state.queue == 1 and state.queue[1] == "keep queued work", "singular agent command was queued")
  end
end

T["every slash command reaches its action with its history and draft policy"] = function()
  local state = busy_composer()
  state.capability = { native_compact = true, effort_selection = true, model_selection = true }
  local harness = "forge.views.harness."
  local recorded, call = nil, nil
  stub(require(harness .. "prompt_history"), "record", function(text) recorded = text end)
  stub(require(harness .. "prompt_submission"), "admit_execution", function() return true end)
  local stubbed = {}
  local function watch(target)
    if stubbed[target] then return end
    stubbed[target] = true
    local module, name = target:match("^(.*)%.([^.]+)$")
    stub(require(harness .. module), name, function(...) call = { target = target, n = select("#", ...), ... } end)
  end
  local function first(expected) return function(args) eq(args[1], expected) end end
  local function second(expected) return function(args) eq(args[2], expected) end end
  local function task(expected) return function(args) eq({ args[1], args[2] }, { expected, call.command }) end end
  local function permission(expected) return function(args)
    eq({ args[1], args.n }, { { action = "permission", change = expected }, 1 })
  end end
  local function current_session(args) eq(args[1] == state, true) end

  -- Each row is the command, its action, whether history records it and whether the action owns the draft.
  local routes = {
    { "/capabilities", "capability_picker.open", false },
    { "/info", "session_actions.open_info_picker", false },
    { "/usage", "provider_usage.open", false, check = current_session },
    { "/health", "health_picker.open", false, check = second("editor-session") },
    { "/context", "context.open", false, check = current_session },
    { "/artifacts", "timeline_actions.browse_artifacts", false, check = current_session },
    { "/queue clear", "input_state.clear_queue", false, check = current_session },
    { "/bg", "session_actions.open_background_picker", false },
    { "/task", "task.open", false, check = current_session },
    { "/plan", "task.plans", false, check = function(args) eq(args[3], false) end },
    { "/task new", "task.new", false },
    { "/recap", "recap.request", false, check = current_session },
    { "/detach", "picker_host.choose", false, check = second("Remove attachment") },
    { "/tui", "session_actions.toggle_tui_test", true, check = current_session },
    { "/effort", "model_settings.select_effort", true },
    { "/effort  high", "model_settings.configure", true, check = first({ effort = "high" }) },
    { "/model", "model_settings.select_model", true },
    { "/fast", "model_settings.toggle_service_tier", true, check = first("fast") },
    { "/ultrafast", "model_settings.toggle_service_tier", true, check = first("ultrafast") },
    { "/provider", "session_actions.select_provider", true },
    { "/checks", "checks.open", true, check = current_session },
    { "/checks  edit on", "checks.set_editing", true, check = second(true) },
    { "/checks edit off", "checks.set_editing", true, check = second(false) },
    { "/skills", "session_actions.open_skill_picker", true, check = first(nil) },
    { "/instructions", "session_actions.open_instruction_picker", true },
    { "/mcp", "session_actions.open_mcp_picker", true, check = first(nil) },
    { "/clear", "open_view.new_session", true, check = second({ open_mode = "current" }) },
    { "/new", "open_view.new_session", true, check = second({ open_mode = "tab" }) },
    { "/new orchard", "open_view.new_session", true, check = first("orchard") },
    { "/questions", "session_sync.reopen_question", true },
    { "/agents", "timeline_actions.open_agent_picker", true },
    { "/agents main", "timeline_actions.select_agent", true, check = first("main") },
    { "/agents edit", "subagent_profiles.open", true, check = function(args) eq(args[3], nil) end },
    { "/agents edit reviewer", "subagent_profiles.open", true, check = function(args) eq(args[3], "reviewer") end },
    { "/last", "session_actions.open_last_session", true },
    { "/compact", "task_commands.compact", true },
    { "/permissions", "session_actions.open_permissions", true, check = first(nil) },
    { "/sessions", "session_actions.open_session_picker", true },
    { "/s", "session_actions.open_session_picker", true },
    { "/config", "session_actions.open_config", true, check = first(nil) },
    { "/rename", "session_actions.rename_session", true, check = first("") },
    { "/rename Pear orchard", "session_actions.rename_session", true, check = first("Pear orchard") },
    { "/r Pear", "session_actions.rename_session", true, check = first("Pear") },
    { "/log", "settings.log", true, check = second("") },
    { "/log open", "settings.log", true, check = second("open") },
    { "/log none", "settings.log", true, check = second("none") },
    { "/log error", "settings.log", true, check = second("error") },
    { "/log warn", "settings.log", true, check = second("warn") },
    { "/log info", "settings.log", true, check = second("info") },
    { "/log trace", "settings.log", true, check = second("trace") },
    { "/log clear", "settings.log", true, check = second("clear") },
    { "/read full", "task_commands.apply", true, check = permission({ kind = "toggle_read_scope" }) },
    { "/write", "task_commands.apply", true, check = permission({ kind = "toggle_write_enabled" }) },
    { "/write full", "task_commands.apply", true, check = permission({ kind = "toggle_write_scope" }) },
    { "/ask", "task_commands.apply", true, check = permission({ kind = "set_approval", mode = "ask" }) },
    { "/deny", "task_commands.apply", true, check = permission({ kind = "set_approval", mode = "deny" }) },
    { "/allow", "task_commands.apply", true, check = permission({ kind = "set_approval", mode = "allow" }) },
    { "/yolo", "task_commands.apply", true, check = permission({ kind = "enable_yolo" }) },
    { "/task resume", "task_commands.apply", true, true, check = task({ action = "resume" }) },
    { "/task pause", "task_commands.apply", true, true, check = task({ action = "pause" }) },
    { "/task clear", "task_commands.apply", true, true, check = task({ action = "clear" }) },
    { "/plan resume", "task_commands.apply", true, true, check = task({ action = "resume" }) },
    { "/plan cancel", "task_commands.apply", true, true, check = task({ action = "clear" }) },
    { "/plan accept on", "task_commands.apply", true, true, check = task({ action = "plan_accept", enabled = true }) },
    { "/plan accept off", "task_commands.apply", true, true, check = task({ action = "plan_accept", enabled = false }) },
    { "/plan plant pears", "task_commands.apply", true, true, check = task({ action = "plan", text = "plant pears" }) },
    { "/goal pause", "task_commands.apply", true, true, check = task({ action = "pause" }) },
    { "/goal resume", "task_commands.apply", true, true, check = task({ action = "resume" }) },
    { "/goal clear", "task_commands.apply", true, true, check = task({ action = "clear" }) },
    { "/goal plant pears", "task_commands.apply", true, true, check = task({ action = "goal", text = "plant pears" }) },
    { "/worktree plant pears", "worktree.start", true, true,
      check = function(args) eq({ args[1] == state, args[2].text }, { true, "plant pears" }) end },
    -- These actions take the draft so a refused request can restore it.
    { "/fork", "session_actions.fork_session", true, check = first(nil) },
    { "/fork Pear orchard", "session_actions.fork_session", true, check = first("Pear orchard") },
    { "/fork-at", "rollback.open_fork_at_picker", true },
    { "/undo", "rollback.open_undo_picker", true },
    { "/btw Why pears?", "session_actions.fork_session", true,
      check = function(args) eq({ args[1], args[2].aside_prompt.text }, { nil, "Why pears?" }) end },
  }
  for _, route in ipairs(routes) do watch(route[2]) end
  local covered = {}
  for _, route in ipairs(routes) do
    local command, target, records, keeps = unpack(route)
    recorded, call = nil, nil
    buffer.set(state.composer_buf, { command })
    require("forge.views.harness.commands").submit()
    assert(call, command .. " did not run an action")
    call.command = command
    eq({ command, call.target, recorded }, { command, target, records and command or nil })
    eq({ command, buffer.text(state.composer_buf) }, { command, keeps and command or "" })
    if route.check then route.check(call) end
    covered[command:gsub("%s+", " ")] = true
    covered[command:match("^%S+")] = true
  end
  -- These commands act before routing.
  for _, command in ipairs({ "/activate", "/deactivate", "/debug", "/report bug", "/report feat" }) do covered[command] = true end
  local missing = vim.tbl_filter(function(item) return not covered[item.label] end,
    require("forge.shared.prompt.slash_command").suggestions)
  eq(missing, {})
end

T["an empty plan picker explains that the session has no plans"] = function()
  local state, mock = harness_view.open()
  local rpc = require("forge.rpc")
  local picker = require("forge.views.picker")
  MiniTest.finally(picker.close)
  mock.host:handle(rpc.session.plan_list, function(request) request:reply({}) end)
  buffer.set(state.composer_buf, { "/plan" })
  require("forge.views.harness.commands").submit()
  wait_until(function() return picker.is_open("harness-task") end, "plan picker did not open")
  assert(buffer.text(picker._state_for_test().buf):find("No matching tasks or plans in this session.", 1, true))
end

T["artifact key opens the plan awaiting review before listing artifacts"] = function()
  local state = harness_view.open()
  local actions = require("forge.views.harness.timeline_actions")
  local opened
  stub(actions, "open_artifact", function(_, artifact) opened = artifact.id end)
  state.active_plan = { id = "pending-plan", state = "awaiting_review" }
  require("forge.shared.view_command_set").invoke(state.command_set, "open_artifact", {})
  eq(opened, "pending-plan")
end
T["ask_about_timeline_selection"] = function()
  require("forge.infra.config").setup({})
  local state = require("forge.session").harness
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab =
    require("forge.views.harness.layout").open("ask-selection")
  require("forge.views.harness.commands").attach_transcript(state.transcript_buf)
  vim.bo[state.transcript_buf].modifiable = true
  buffer.set(state.transcript_buf, { "prefix café", "", "last suffix" })
  vim.bo[state.transcript_buf].modifiable = false
  buffer.set(state.composer_buf, { "Existing draft" })
  vim.api.nvim_set_current_win(state.transcript_win)
  local register = vim.fn.getreginfo('"')
  MiniTest.finally(function()
    pcall(keymap.feed, "<Esc>")
    pcall(vim.fn.setreg, '"', register)
  end)
  vim.fn.setreg('"', "keep register")

  -- Select backwards, ending partway through each nonempty line.
  vim.api.nvim_win_set_cursor(state.transcript_win, { 3, 3 })
  keymap.feed("v")
  vim.api.nvim_win_set_cursor(state.transcript_win, { 1, 7 })
  keymap.feed("A", "xt!")
  eq(vim.api.nvim_get_current_win(), state.composer_win)
  eq(vim.api.nvim_get_mode().mode, "i")
  eq(vim.api.nvim_win_get_cursor(state.composer_win), { 7, 0 })
  keymap.feed("Why?", "xt!")
  eq(buffer.lines(state.composer_buf), { "Existing draft", "", "> café", ">", "> last", "", "Why?" })
  eq(vim.fn.getreg('"'), "keep register")

  keymap.feed("<Esc>")
  buffer.set(state.composer_buf, { "" })
  vim.api.nvim_set_current_win(state.transcript_win)
  vim.api.nvim_win_set_cursor(state.transcript_win, { 3, 0 })
  keymap.feed("<C-v>2lA", "xt!")
  eq(buffer.lines(state.composer_buf), { "> las", "", "" })
  keymap.feed("<Esc>")
  vim.api.nvim_set_current_win(state.transcript_win)
  keymap.feed("VA", "xt!")
  eq(buffer.lines(state.composer_buf), { "> las", "", "> last suffix", "", "" })
  keymap.feed("<Esc>")
end

local function scrolled_transcript()
  vim.o.columns, vim.o.lines = 110, 24
  vim.api.nvim__inspect_cell(1, 0, 0)
  local state, mock = harness_view.open()
  local document = state.transcript_view.transcript
  local function block(exchange, name, text)
    return { id = exchange .. ":" .. name, text = text, metadata = {
      target = {}, decoration = {}, editable_region = {}, transcript_exchange = exchange,
    } }
  end
  local function prompt(exchange, text)
    local opening = block(exchange, "prompt", { "● " .. text })
    opening.metadata.layout = { indent = 2, marker = { text = "●", capture = "ForgeHarnessPrompt" } }
    return opening
  end
  local rows = vim.tbl_map(tostring, vim.fn.range(1, 60))
  local steer = prompt("steer", "Follow up")
  steer.metadata.transcript_exchange = "42"
  mock.staged_response = { document = document.document, revision = document.revision + 1, block = {
    mock_client.recording("expanded-prompt.json"), steer, block("42", "tool", rows),
    prompt("43", "Next exchange"), block("43", "response", rows),
  } }
  state.transcript_view.sync()
  wait_until(function() return document.block["43:response"] ~= nil end, "missing transcript")
  local function pan(window, first)
    vim.api.nvim_win_call(window, function()
      vim.fn.winrestview({ topline = first, lnum = first + 5, col = 0 })
    end)
    vim.api.nvim_exec_autocmds("WinScrolled", { pattern = tostring(window) })
    vim.cmd("redraw!")
  end
  return state, pan, mock
end

local function pinned_prompt(window)
  for _, candidate in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
    local config = vim.api.nvim_win_get_config(candidate)
    if vim.bo[vim.api.nvim_win_get_buf(candidate)].filetype == "ForgeHarnessPromptHeader"
      and vim.api.nvim_win_get_position(candidate)[2] == vim.api.nvim_win_get_position(window)[2]
      and not config.focusable and vim.api.nvim_win_get_height(candidate) == 1 then
      return buffer.text(vim.api.nvim_win_get_buf(candidate)), candidate
    end
  end
end

T["scrolling_pins_the_opening_preview_and_releases_it_at_the_next_prompt"] = function()
  local state, pan = scrolled_transcript()
  local window = state.transcript_win
  local tick = vim.api.nvim_buf_get_changedtick(state.transcript_buf)
  pan(window, 3)
  local preview = "▸ Compare [Image #1] <lib.rs> <quote>"
  wait_until(function() return pinned_prompt(window) == preview end, "missing expanded prompt preview")
  local _, header = pinned_prompt(window)
  vim.cmd("redraw!")
  eq(vim.api.nvim_win_get_position(header)[1], vim.api.nvim_win_get_position(window)[1] + 1)
  eq(vim.fn.screenpos(header, 1, 1).row, vim.fn.screenpos(window, 3, 1).row)
  pan(window, 24)
  eq(pinned_prompt(window), preview)
  eq(vim.fn.line("w0", window), 24)
  eq(vim.api.nvim_win_get_cursor(window), { 29, 0 })
  pan(window, 67)
  wait_until(function() return not pinned_prompt(window) end, "duplicated the visible prompt")
  pan(window, 72)
  wait_until(function() return pinned_prompt(window) == "● Next exchange" end, "missing next prompt")
  eq(vim.api.nvim_get_current_win(), state.composer_win)
  eq(vim.api.nvim_buf_get_changedtick(state.transcript_buf), tick)
end

T["sticky_prompt_visibility_changes_without_scrolling"] = function()
  local state, pan = scrolled_transcript()
  local window = state.transcript_win
  pan(window, 72)
  wait_until(function() return pinned_prompt(window) == "● Next exchange" end, "missing prompt")
  local function toggle(enabled)
    assert(require("forge.views.harness.snapshot").apply(state, {
      session = state.session, show_sticky_prompt = enabled,
    }))
    eq(vim.fn.line("w0", window), 72)
  end
  toggle(false)
  wait_until(function() return not pinned_prompt(window) end, "prompt still pinned")
  toggle(true)
  wait_until(function() return pinned_prompt(window) == "● Next exchange" end, "prompt not restored")
end

T["pinned_prompts_follow_each_split_without_covering_the_active_cursor"] = function()
  local state, pan = scrolled_transcript()
  local first = state.transcript_win
  local second = vim.api.nvim_open_win(state.transcript_buf, false, { split = "right", win = first })
  pan(first, 24)
  pan(second, 72)
  wait_until(function() return pinned_prompt(first) and pinned_prompt(second) end, "missing split headers")
  eq(pinned_prompt(first), "▸ Compare [Image #1] <lib.rs> <quote>")
  eq(pinned_prompt(second), "● Next exchange")
  local _, header = pinned_prompt(second)
  vim.api.nvim_win_close(second, true)
  wait_until(function() return not vim.api.nvim_win_is_valid(header) end, "orphaned split header")
  vim.api.nvim_set_current_win(first)
  vim.wo[first].scrolloff = 0
  vim.api.nvim_win_set_cursor(first, { 24, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.transcript_buf })
  wait_until(function() return not pinned_prompt(first) end, "header hid the cursor")
  eq(vim.api.nvim_win_get_cursor(first), { 24, 0 })
end

T["pinned_prompt_refreshes_on_publication_and_leaves_with_the_transcript"] = function()
  local state, pan, mock = scrolled_transcript()
  local window = state.transcript_win
  pan(window, 24)
  wait_until(function() return pinned_prompt(window) ~= nil end, "no pinned prompt")
  local _, header = pinned_prompt(window)
  local document = state.transcript_view.transcript
  local prompt = mock_client.recording("expanded-prompt.json")
  prompt.text[1] = "● Updated"
  prompt.metadata.prompt_preview = "● Updated <lib.rs> <quote>"
  mock.staged_response = { document = document.document, revision = document.revision + 1, block = {
    prompt, { id = "42:tool", text = vim.tbl_map(tostring, vim.fn.range(1, 60)), metadata = {
      target = {}, decoration = {}, editable_region = {}, transcript_exchange = "42",
    } },
  } }
  state.transcript_view.sync()
  wait_until(function() return pinned_prompt(window) == "▸ Updated <lib.rs> <quote>" end, "stale prompt")
  vim.wo[window].winfixbuf = false
  vim.api.nvim_win_set_buf(window, vim.api.nvim_create_buf(false, true))
  wait_until(function() return not vim.api.nvim_win_is_valid(header) end, "left a header over another buffer")
end

---Reply to `session.transcript.get` with the first page of a read-only document.
---@param request table
---@param session table
---@param block table[]
local function saved_transcript_reply(request, session, block)
  local document = request.spec.params.attachment.document_id
  return { session = session, show_transcript_guides = false, show_exchange_timestamps = false,
    show_sticky_prompt = false, document = {
      transcript = { document = document, revision = 0, block = block },
      status = { document = document .. ":status", revision = 0, block = {} },
    } }
end

T["saved_transcript_releases_its_pinned_preview_when_closed"] = function()
  local rpc, host = require("forge.rpc"), mock_client.new()
  host:respond(rpc.active.document, { patch = {} })
  local saved = require("forge.views.harness.saved_transcript")
  local window = vim.api.nvim_get_current_win()
  local requested = require("forge.views.harness.session_open").attachment(window)
  local result = saved_transcript_reply({ spec = { params = { attachment = requested } } },
    { id = "saved", name = "History", provider = "mock", workspace = vim.fn.getcwd() },
    { mock_client.recording("expanded-prompt.json"), {
      id = "42:response", text = vim.tbl_map(tostring, vim.fn.range(1, 60)),
      metadata = { target = {}, decoration = {}, editable_region = {}, transcript_exchange = "42" },
    } })
  result.attachment = { request = requested, document = result.document }
  local before = #vim.api.nvim_list_bufs()
  local view = saved.open(result, window, { retry = function() end, open_parent = function() end, fork = function() end })
  eq(#vim.api.nvim_list_bufs(), before + 2)
  local prompt, failure = view.transcript_view.capture_prompt()
  eq({ prompt, failure }, { nil, "This timeline is read-only" })
  MiniTest.finally(function() pcall(saved.release, view) end)
  wait_until(function() return view.transcript_view.ready end, "saved transcript did not render")
  vim.fn.winrestview({ topline = 12, lnum = 18, col = 0 })
  vim.cmd("redraw!")
  local settled = false
  vim.schedule(function() settled = true end)
  wait_until(function() return settled end, "saved view did not settle")
  eq(pinned_prompt(window), nil)
  result.show_sticky_prompt = true
  saved.refresh(view, result, function() end)
  wait_until(function() return pinned_prompt(window) == "▸ Compare [Image #1] <lib.rs> <quote>" end, "missing saved header")
  saved.release(view, true)
  eq(pinned_prompt(window), nil)
end

T["transcript_screen_rows_stay_stable_through_content_and_status_shrinkage"] = function()
  vim.o.columns, vim.o.lines = 100, 30
  vim.api.nvim__inspect_cell(1, 0, 0)
  local layout = require("forge.views.harness.layout")
  local replica = require("forge.buffer")
  local transcript, window, _, composer = layout.open("stable-screen")
  local document = replica.open("stable-screen", { buffer = transcript, generated = true,
    expected_changedtick = vim.api.nvim_buf_get_changedtick(transcript),
    preserve_view = true, preserve_topline = true })
  local status = require("forge.views.harness.status_view").new({
    transcript = document, transcript_window = window, composer_window = composer,
    alive = function() return true end, notice = error, recover = function() end,
  })
  MiniTest.finally(function() pcall(status.close, status) end)

  local function render_status(rows)
    status.snapshot = { block = #rows > 0 and { { text = rows, metadata = {} } } or {} }
    status:render()
    vim.cmd("redraw!")
  end

  local function render_content(count)
    local body = {}
    for index = 1, count do body[index] = "Progress " .. index end
    assert(replica.apply_snapshot(document, { document = document.document, revision = (document.revision or 0) + 1,
      block = {
        { id = "history", text = vim.tbl_map(tostring, vim.fn.range(1, 40)), metadata = { target = {}, decoration = {}, editable_region = {} } },
        { id = "prompt", text = { "Keep this prompt still" }, metadata = { target = {}, decoration = {}, editable_region = {} } },
        { id = "progress", text = body, metadata = { target = {}, decoration = {}, editable_region = {} } },
        { id = "response", text = { "Response" }, metadata = { target = {}, decoration = {}, editable_region = {} } },
      } }).kind == "Applied")
    layout.follow_tail(transcript, window)
    vim.cmd("redraw!")
  end

  local function position()
    return { prompt = vim.fn.screenpos(window, 41, 1).row, top = vim.fn.line("w0", window),
      focused = vim.api.nvim_get_current_win() == composer }
  end

  render_status({ "Working", "First check", "Second check", "Third check" })
  render_content(10)
  local before = position()
  assert(before.prompt > 0, "the prompt must be visible before folding")
  render_content(1)
  eq(position(), before)
  for _, rows in ipairs({ { "Working" }, {}, { "Working", "Question" }, {}, { "Questions", "Choose a model" } }) do
    render_status(rows)
    eq(position(), before)
  end
  render_content(40)
  local grown = position()
  assert(grown.top > before.top, "new content must scroll into view")
  eq(grown.focused, true)
end

T["exchange_timestamp_ages_above_the_prompt_without_editing_it"] = function()
  vim.api.nvim__inspect_cell(1, 0, 0)
  local opened = os.time({ year = 2025, month = 12, day = 8, hour = 14, min = 30 })
  local now, tick, stopped = opened
  stub(require("forge.integrations.datetime"), "now", function() return now end)
  stub(require("forge.infra.render_loop"), "every", function(interval, callback)
    eq(interval, 60000)
    tick = callback
    return function() stopped = true end
  end)
  require("forge.infra.highlights").setup()
  local replica = require("forge.buffer")
  local transcript = replica.open("timestamps", {
    filetype = "ForgeHarness", source_layout = true, preserve_view = true, preserve_topline = true,
  })
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, transcript.buffer)
  require("forge.input").open(transcript, window, { fold_markers = true })
  local prompt = { id = "1:prompt", text = { "Review" }, metadata = {
    target = {}, decoration = {}, editable_region = {}, transcript_exchange = "1",
    exchange_opened_at_ms = opened * 1000, layout = { indent = 2, marker = { text = "●", capture = "ForgeHarnessPrompt" } },
  } }
  eq(replica.apply_snapshot(transcript, {
    document = transcript.document, revision = 0, block = { prompt },
  }).kind, "Applied")
  local function label(seconds)
    now = opened + seconds
    tick()
    vim.cmd("redraw!")
    local row = vim.fn.screenpos(window, 1, 1).row - 2
    local muted = vim.api.nvim_get_hl(0, { name = "ForgeHarnessTimestamp", link = false }).fg
    eq(vim.api.nvim__inspect_cell(1, row, 0)[2].foreground, muted)
    local cells = {}
    for column = 0, 31 do cells[#cells + 1] = vim.api.nvim__inspect_cell(1, row, column)[1] end
    return vim.trim(table.concat(cells))
  end
  eq(label(0), "Just now")
  local state = { session = { id = "timestamps" }, transcript_buf = transcript.buffer,
    transcript_view = { transcript = transcript } }
  local function toggle(enabled)
    assert(require("forge.views.harness.snapshot").apply(state, {
      session = state.session, show_exchange_timestamps = enabled,
    }))
    vim.cmd("redraw!")
  end
  toggle(false)
  eq(stopped, true)
  eq(vim.fn.screenpos(window, 1, 1).row, vim.api.nvim_win_get_position(window)[1] + 1)
  stopped = false
  toggle(true)
  eq(label(0), "Just now")
  eq(label(60), "1 minute ago")
  eq(label(3600), "1 hour ago")
  eq(label(86400), "Yesterday at 2:30 PM")
  eq(label(2 * 86400), "Monday at 2:30 PM")
  eq(label(7 * 86400), "Dec 8 at 2:30 PM")
  eq(label(31 * 86400), "Dec 8, 2025 at 2:30 PM")
  eq(vim.api.nvim_buf_line_count(transcript.buffer), 1)
  local next_prompt = vim.deepcopy(prompt)
  next_prompt.id, next_prompt.metadata.transcript_exchange = "2:prompt", "2"
  next_prompt.metadata.exchange_opened_at_ms = now * 1000
  eq(replica.apply_snapshot(transcript, {
    document = transcript.document, revision = 1, block = { prompt, next_prompt },
  }).kind, "Applied")
  eq(label(31 * 86400 + 60), "Dec 8, 2025 at 2:30 PM")
  local second = vim.fn.screenpos(window, 2, 1).row - 2
  eq(vim.api.nvim__inspect_cell(1, second, 0)[1], "1")
  replica.close(transcript)
  eq(stopped, true)
end

T["only_the_commentary_marker_pulses_until_the_answer_arrives"] = function()
  vim.api.nvim__inspect_cell(1, 0, 0)
  local draw, stopped
  stub(require("forge.infra.render_loop"), "every", function(_, callback, start)
    draw = function(elapsed) callback(start + elapsed) end
    return function() stopped = true end
  end)
  require("forge.infra.highlights").setup()
  local replica = require("forge.buffer")
  local transcript = replica.open("progress", { filetype = "ForgeHarness", source_layout = true })
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, transcript.buffer)
  local function show(revision, capture, text)
    local thinking = { id = "thinking", text = { "Thinking" }, metadata = {
      target = {}, decoration = {}, editable_region = {},
      layout = { indent = 2, marker = { text = "▸", capture = "ForgeHarnessThinking" } },
      node = { id = "thinking", kind = "exchange", display = "heading", default_display = "heading",
        lifecycle = "live", generation = 1, content_revision = 1,
        loaded_rows = 1, loaded_bytes = 8, order = 0, more = false },
    } }
    local block = { id = text, text = { text }, metadata = {
      target = {}, decoration = {}, editable_region = {},
      layout = { indent = 2, marker = { text = "●", capture = capture } },
    } }
    eq(replica.apply_snapshot(transcript, {
      document = transcript.document, revision = revision, block = { thinking, block },
    }).kind, "Applied")
  end
  show(0, "ForgeHarnessProgress", "Editing")
  require("forge.input").open(transcript, window, { fold_markers = true })
  local function colors(now)
    draw(now)
    vim.cmd("redraw!")
    local row = vim.fn.screenpos(window, 1, 1).row - 1
    local cell = vim.api.nvim__inspect_cell(1, row, 0)
    local message = vim.api.nvim__inspect_cell(1, row + 1, 0)
    eq({ cell[1], message[1] }, { "▸", "◉" })
    return { cell[2].foreground, message[2].foreground }
  end
  local thinking = vim.api.nvim_get_hl(0, { name = "ForgeHarnessThinking", link = false }).fg
  eq(colors(0), { thinking, 0x808080 })
  eq(colors(800), { thinking, 0xffffff })
  eq(colors(1600), { thinking, 0x808080 })
  show(1, "ForgeHarnessResponse", "Answer")
  eq(stopped, true)
end

T["transcript_message_guides"] = function()
  vim.o.columns, vim.o.lines = 36, 28
  vim.api.nvim__inspect_cell(1, 0, 0)
  local laststatus, showtabline = vim.o.laststatus, vim.o.showtabline
  MiniTest.finally(function()
    vim.o.laststatus, vim.o.showtabline = laststatus, showtabline
  end)
  vim.o.laststatus, vim.o.showtabline = 0, 0
  require("forge.infra.highlights").setup()
  local replica = require("forge.buffer")
  local transcript = replica.open("message-guides", { filetype = "ForgeHarness", source_layout = true })
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, transcript.buffer)
  local function block(id, rows, marker, capture, indent, preview)
    return { id = id, text = rows, metadata = {
      target = {}, decoration = {}, editable_region = {},
      layout = { indent = indent or 2, marker = { text = marker, capture = capture } },
      node = preview and {
        id = id, kind = "message", lifecycle = "settled", display = "preview", default_display = "preview",
        generation = 1, content_revision = 1, loaded_rows = #rows, loaded_bytes = #table.concat(rows, "\n"),
        order = 0, more = true,
      } or nil,
    } }
  end
  local function section(id, heading, body, capture, kind)
    local parent = block(id, { heading }, "▸", capture)
    local child = block(id .. "-body", { body }, "▸", "Normal", 4)
    parent.metadata.node = {
      id = id, kind = kind, lifecycle = "settled", display = "full", default_display = "full",
      generation = 1, content_revision = 1, loaded_rows = 1, loaded_bytes = #heading, order = 0, more = false,
    }
    parent.metadata.fold = {
      { id = id, start = { row = 0, column = 0 },
        ["end"] = { block = child.id, position = { row = 1, column = 0 } }, closed = false },
    }
    child.metadata.content_node = id
    return { parent, child }
  end
  local wrapped = string.rep("word ", math.ceil(vim.api.nvim_win_get_width(window) / 5))
  local blocks = {
    block("expanded:prompt", { "First prompt", "", "End of prompt" }, "●", "ForgeHarnessPrompt"),
    block("steer", { "Short prompt" }, "●", "ForgeHarnessPrompt"),
    block("response", { "First response", wrapped }, "▸", "ForgeHarnessResponse"),
    block("nested", { "Nested response", "No top-level gutter" }, "●", "ForgeHarnessResponse", 4),
    block("prompt-preview", { "Prompt preview", "", "End of visible prompt" }, "▸", "ForgeHarnessPrompt", 2, true),
    block("response-preview", { "Response preview", wrapped },
      "▸", "ForgeHarnessResponse", 2, true),
  }
  for index = 1, 4 do blocks[index].metadata.transcript_exchange = "expanded" end
  for index = 5, 6 do blocks[index].metadata.transcript_exchange = "preview" end
  local thought = section("thought", "Thinking", "Tools", "ForgeHarnessThinking", "exchange")
  thought[1].metadata.node.lifecycle = "live"
  for _, part in ipairs(thought) do part.metadata.transcript_exchange = "live" end
  vim.list_extend(blocks, thought)
  vim.list_extend(blocks, section("edits", "Edits", "Modified file", "Normal", "group"))
  vim.list_extend(blocks, section("checks", "Checks", "Tests", "Normal", "group"))
  for index = 9, 12 do blocks[index].metadata.transcript_exchange = "checked" end
  blocks[#blocks + 1] = {
    id = "separator", text = { " " }, metadata = { target = {}, decoration = {}, editable_region = {} },
  }
  assert(replica.apply_snapshot(transcript, { document = transcript.document, revision = 0, block = blocks }).kind == "Applied")
  local settings = require("forge.views.harness.layout")
  require("forge.input").open(transcript, window, {
    columns = { signcolumn = "yes:1" }, fold_markers = true,
    wrapping = settings.transcript_wrapping,
  })
  vim.cmd("redraw!")
  local first = vim.fn.screenpos(window, 1, 1).row
  local visible_rows = vim.api.nvim_buf_line_count(transcript.buffer)
  local last = vim.api.nvim_buf_get_lines(transcript.buffer, visible_rows - 1, visible_rows, false)[1]
  local finish = vim.fn.screenpos(window, visible_rows, #last).row
  local guide, styles = {}, {}
  for row = first, finish do
    local cell = vim.api.nvim__inspect_cell(1, row - 1, 0)
    guide[#guide + 1] = cell[1]
    styles[#guide] = cell[2]
  end
  local edge_column = vim.api.nvim_win_get_width(window) - 1
  local steering = vim.api.nvim__inspect_cell(1, first + 2, edge_column)
  for row = first, first + 2 do
    local edge = vim.api.nvim__inspect_cell(1, row - 1, edge_column)
    assert(edge[2].background == steering[2].background, "opening prompt must use the transcript background")
  end
  local state = { session = { id = "message-guides" }, transcript_buf = transcript.buffer }
  local snapshot = require("forge.views.harness.snapshot")
  local function set_guides(enabled)
    assert(snapshot.apply(state, { session = state.session, show_transcript_guides = enabled }))
    vim.cmd("redraw!")
  end
  local tools = vim.fn.screenpos(window, 15, 1).row - 1
  set_guides(false)
  local hidden = vim.api.nvim__inspect_cell(1, tools, 0)[1]
  local heading = vim.api.nvim__inspect_cell(1, tools - 1, 0)[1]
  set_guides(true)
  local restored = vim.api.nvim__inspect_cell(1, tools, 0)[1]
  thought[2].text = { "Tools", "New tool output" }
  thought[1].metadata.fold[1]["end"].position.row = 2
  local update = replica.apply_snapshot(transcript, { document = transcript.document, revision = 1, block = blocks })
  assert(update.kind == "Applied", vim.inspect(update))
  vim.cmd("redraw!")
  local continued = vim.api.nvim__inspect_cell(1, tools, 0)[1]
  local new_end = vim.api.nvim__inspect_cell(1, tools + 1, 0)[1]
  local folded_checks = block("folded-checks", { "Checks (collapsed)" }, "▸", "Normal")
  folded_checks.metadata.transcript_exchange = "live"
  folded_checks.metadata.node = {
    id = "folded-checks", kind = "group", lifecycle = "settled", display = "heading", default_display = "heading",
    generation = 1, content_revision = 1, loaded_rows = 1, loaded_bytes = 18, order = 0, more = false,
  }
  table.insert(blocks, 9, folded_checks)
  local folded = replica.apply_snapshot(transcript, { document = transcript.document, revision = 2, block = blocks })
  assert(folded.kind == "Applied", vim.inspect(folded))
  vim.cmd("redraw!")
  local before_heading = vim.api.nvim__inspect_cell(1, tools + 1, 0)[1]
  local last_marker = vim.api.nvim__inspect_cell(1, tools + 2, 0)[1]
  local prompt_color = vim.api.nvim_get_hl(0, { name = "ForgeHarnessPrompt", link = false }).fg
  local response_guide_color = vim.api.nvim_get_hl(0, { name = "ForgeHarnessMessageGuide", link = false }).fg
  eq(guide, { "●", "│", "│", "●", "▾", "│", "╰", " ", " ",
    "▸", "│", "│", "▸", "│", "╰", "▾", "╰", "▾", "│", "▾", "╰", " " })
  eq({ hidden, heading, restored, continued, new_end, before_heading, last_marker }, { " ", "▾", "╰", "│", "╰", "│", "▸" })
  for _, row in ipairs({ 1, 2, 3, 10, 11, 12 }) do
    eq(styles[row].foreground, prompt_color, { fail_reason = "prompt gutter row " .. row })
  end
  for _, row in ipairs({ 6, 7, 14, 15, 17, 19, 21 }) do
    eq(styles[row].foreground, response_guide_color, { fail_reason = "neutral gutter row " .. row })
  end
  eq(buffer.lines(transcript.buffer), { "First prompt", "", "End of prompt", "Short prompt",
    "First response", wrapped, "Nested response", "No top-level gutter",
    "Prompt preview", "", "End of visible prompt", "Response preview", wrapped,
    "Thinking", "Tools", "New tool output", "Checks (collapsed)", "Edits", "Modified file", "Checks", "Tests", " " })
end

local function gutter_editor()
  local options = {
    columns = 72, lines = 28, laststatus = 0, showtabline = 0, showmode = false, ruler = false,
  }
  local saved_options = {}
  for option, value in pairs(options) do
    saved_options[option] = vim.o[option]
    vim.o[option] = value
  end

  local highlights = {
    Normal = { fg = 0xffffff, bg = 0x000000 },
    Visual = { bg = 0x123456 },
    DiffAdd = { fg = 0x00ff00, bg = 0x002800 },
    DiffDelete = { fg = 0xff0000, bg = 0x280000 },
  }
  local saved_highlights = {}
  for group, value in pairs(highlights) do
    saved_highlights[group] = vim.api.nvim_get_hl(0, { name = group, create = false })
    vim.api.nvim_set_hl(0, group, value)
  end

  local editor = { clipboard = {} }
  local function copy(lines, kind)
    editor.clipboard.lines, editor.clipboard.kind = lines, kind
  end
  local function paste() return { {}, "V" } end
  local original_clipboard = vim.g.clipboard
  vim.g.clipboard = {
    name = "Harness fixture",
    copy = { ["+"] = copy, ["*"] = copy },
    paste = { ["+"] = paste, ["*"] = paste },
  }

  function editor.escape()
    keymap.feed("<Esc>", "nx")
    vim.api.nvim_exec_autocmds("ModeChanged", {})
  end

  vim.api.nvim__inspect_cell(1, 0, 0)
  MiniTest.finally(function()
    pcall(editor.escape)
    vim.g.clipboard = original_clipboard
    for group, value in pairs(saved_highlights) do vim.api.nvim_set_hl(0, group, value) end
    for option, value in pairs(saved_options) do vim.o[option] = value end
  end)
  return editor
end

local function gutter_transcript()
  local editor = gutter_editor()
  local config = require("forge.infra.config")
  config.setup({})
  local with_status = dofile("nvim/plugins/forge/tests/support/presentation_status.lua")
  local presentation
  MiniTest.finally(function()
    if presentation then pcall(presentation.close, { session_stopped = true }) end
  end)
  local host = mock_client.new()
  local rpc = require("forge.rpc")
  host:respond(rpc.active.input_get, { revision = 0, messages = {}, suspended = false, execution_busy = false })
  host:handle(rpc.active.document, function(request)
    local params = request.spec.params
    if params.operation == "open" then
      -- The case publishes the opening snapshot or rejects the request.
      return
    elseif params.operation == "background_terminals" then
      request:reply({ supported = false })
    else
      local reply = with_status(params, function(result) request:reply(result) end)
      reply({ patch = {} })
    end
  end)
  local state = require("forge.session").harness
  state.session = { id = "gutter-selection", provider = "mock", model = "mock", approval_mode = "ask" }
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab =
    require("forge.views.harness.layout").open("gutter-selection")
  require("forge.views.harness.session_sync").attach(require("forge.session").harness, require("forge.views.harness.commands").bind)
  vim.api.nvim_set_current_win(state.transcript_win)
  presentation = require("forge.views.harness.transcript_view").open({
    session_id = state.session.id, transcript_buffer = state.transcript_buf,
    transcript_window = state.transcript_win, composer_buffer = state.composer_buf,
    is_alive = function() return true end, notice = function(message) error(message) end,
  }, function(owner, message) assert(owner, message) end)
  state.transcript_view = presentation
  local source = {
    "Modified src/presentation.rs +14 -7", "@@ -6,2 +6,3 @@",
    "use bevy::prelude::*;", "use bevy::text::FontSize;",
    "use bevy::transform::TransformSystems;", "",
    "    a long source line that wraps across the narrow transcript window and continues onto another screen row",
  }
  local metadata = { target = {}, editable_region = {}, decoration = {}, gutter = {}, layout = { indent = 4 } }
  for row = 2, 6 do
    local capture = row == 3 and "DiffDelete" or row == 4 and "DiffAdd" or "LineNr"
    local sign = row == 3 and "-" or row == 4 and "+" or " "
    metadata.gutter[#metadata.gutter + 1] = { position = { row = row, column = 0 }, priority = 100,
      chunk = { { text = "  6", capture = capture }, { text = "  ", capture = capture },
        { text = "7 " .. sign .. " ", capture = capture } } }
  end
  local open_request = host:take(rpc.active.document)
  local document = open_request.spec.params.document
  open_request:reply({
    transcript = { document = document, revision = 0, block = { { id = "diff", text = source, metadata = metadata } } },
    status = { document = document .. ":status", revision = 0, block = {} },
  })
  wait_until(function() return presentation.ready end, "gutter presentation did not finish opening")
  editor.prior_copy_count = 0
  vim.keymap.set("x", "<Space>l", function() editor.prior_copy_count = editor.prior_copy_count + 1 end,
    { buffer = state.transcript_buf })
  function editor.move(row)
    vim.api.nvim_win_set_cursor(state.transcript_win, { row, 0 })
    vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.transcript_buf })
  end
  function editor.start(row)
    editor.move(row)
    keymap.invoke("W")
    assert(vim.api.nvim_get_mode().mode == "V")
  end
  vim.wo[state.transcript_win].winbar = ""
  editor.state, editor.transcript_view = state, presentation
  editor.source, editor.host = source, host
  return editor
end

T["gutter_selection"] = function()
  local editor = gutter_transcript()
  local presentation = editor.transcript_view
  local source = editor.source
  editor.move(3)
  assert(vim.fn.getcurpos()[4] == 0, "ordinary timeline cursor gained a gutter offset")
  editor.start(4)
  editor.move(6)
  assert(presentation.transcript.gutter_selection.first == 4 and presentation.transcript.gutter_selection.last == 6)
  editor.move(3)
  assert(presentation.transcript.gutter_selection.first == 3 and presentation.transcript.gutter_selection.last == 4)
  editor.escape()
  editor.start(3)
  editor.move(5)
  vim.cmd("redraw!")
  assert(vim.api.nvim_get_mode().mode == "V", "redrawing changed Visual Line mode")
  local selection = presentation.transcript.gutter_selection
  for row = selection.first, selection.last do
    local position = vim.fn.screenpos(editor.state.transcript_win, row, 1)
    local cursor_column = position.col + require("forge.gutter").bounds(presentation.transcript, row).width
    for column = position.col, cursor_column + #source[row] - 1 do
      if row ~= vim.fn.line(".") or column ~= cursor_column then
        assert(vim.api.nvim__inspect_cell(1, position.row - 1, column - 1)[2].background == 0x123456,
          "selected text or gutter cell lost Visual at " .. row .. ":" .. column)
      end
    end
  end
  editor.escape()
  assert(presentation.transcript.gutter_selection == nil)
  keymap.invoke("<Space>l", { mode = "x" })
  assert(editor.prior_copy_count == 1)
end

T["gutter_copy_and_ask_include_the_displayed_prefix"] = function()
  local editor = gutter_transcript()
  local state = editor.state
  local presentation = editor.transcript_view
  local source = editor.source
  local clipboard = editor.clipboard
  editor.start(3)
  editor.move(6)
  local selected_column = {}
  for row = 3, 6 do
    selected_column[row] = vim.api.nvim_eval_statusline(vim.wo.statuscolumn, {
      winid = state.transcript_win, use_statuscol_lnum = row,
    }).str
  end
  keymap.invoke("<Space>l", { mode = "x" })
  assert(clipboard.kind == "V")
  for index = 1, 4 do
    local layout = require("forge.gutter").bounds(presentation.transcript, index + 2)
    local prefix = {}
    for _, insertion in ipairs(layout.insertion) do
      for _, chunk in ipairs(insertion.chunk) do prefix[#prefix + 1] = chunk.text end
    end
    local column = selected_column[index + 2]
    assert(clipboard.lines[index] == column .. table.concat(prefix) .. source[index + 2],
      "copied gutter differs from display: " .. vim.inspect({
        actual = clipboard.lines[index], expected = column .. table.concat(prefix) .. source[index + 2],
      }))
  end
  assert(presentation.transcript.gutter_selection == nil and vim.api.nvim_get_mode().mode == "n")
  assert(vim.deep_equal(vim.api.nvim_buf_get_lines(state.transcript_buf, 0, -1, true), source))
  editor.start(3)
  editor.move(6)
  keymap.invoke("A", { mode = "x" })
  assert(vim.api.nvim_get_current_win() == state.composer_win and presentation.transcript.gutter_selection == nil)
  local quoted = {}
  for index = 1, 4 do quoted[index] = "> " .. clipboard.lines[index] end
  local draft = vim.api.nvim_buf_get_lines(state.composer_buf, 0, -1, true)
  vim.list_extend(quoted, { "", "" })
  assert(vim.deep_equal(draft, quoted), vim.inspect({ draft = draft, expected = quoted }))
  assert(vim.fn.maparg("A", "x", false, true).buffer ~= 1, "composer binds timeline ask")
end

T["gutter_selection_highlights_empty_rows_and_wrapped_continuations"] = function()
  local editor = gutter_transcript()
  local state = editor.state
  editor.start(6)
  vim.cmd("redraw!")
  local position = vim.fn.screenpos(state.transcript_win, 6, 1)
  assert(vim.api.nvim__inspect_cell(1, position.row - 1, position.col - 1)[2].background == 0x123456,
    "empty row gutter lost Visual")
  editor.escape()
  editor.start(7)
  vim.cmd("redraw!")
  position = vim.fn.screenpos(state.transcript_win, 7, 1)
  assert(vim.api.nvim__inspect_cell(1, position.row, position.col + 11)[2].background == 0x123456,
    "wrapped continuation lost Visual")
  editor.escape()
end

T["gutter_selection_is_local_to_the_transcript_window"] = function()
  local editor = gutter_transcript()
  local state = editor.state
  vim.cmd("vsplit")
  local other_window = vim.api.nvim_get_current_win()
  vim.api.nvim_set_current_win(state.transcript_win)
  editor.start(4)
  vim.cmd("redraw!")
  local other = vim.fn.screenpos(other_window, 4, 1)
  assert(vim.api.nvim__inspect_cell(1, other.row - 1, other.col - 1)[2].background ~= 0x123456,
    "selection leaked into another split")
  editor.escape()
  vim.api.nvim_win_close(other_window, true)
  editor.start(4)
  vim.api.nvim_set_current_win(state.composer_win)
  assert(editor.transcript_view.transcript.gutter_selection == nil, "buffer leave retained selection")
  assert(vim.fn.maparg("W", "n", false, true).buffer ~= 1, "composer binds gutter selection")
  editor.escape()
end

T["gutter_key_can_be_remapped_or_disabled"] = function()
  local editor = gutter_transcript()
  local state = editor.state
  local binding = require("keyhelp.mappings").collect(state.transcript_buf, "n").W
  assert(binding.local_map and binding.desc:find("including the diff gutter", 1, true))
  require("keyhelp").open()
  keymap.invoke("<F2>")
  assert(buffer.find_row(0, " W +%S", { pattern = true }), "Keyhelp omitted W")
  keymap.invoke("<Esc>")
  local config = require("forge.infra.config")
  config.setup({ keymaps = { harness = { visual_line_with_gutter = "gW" } } })
  vim.keymap.del("n", "W", { buffer = state.transcript_buf })
  require("forge.views.harness.commands").attach_transcript(state.transcript_buf)
  assert(keymap.get("gW").buffer == 1)
  config.setup({ keymaps = { harness = { visual_line_with_gutter = false } } })
  vim.keymap.del("n", "gW", { buffer = state.transcript_buf })
  require("forge.views.harness.commands").attach_transcript(state.transcript_buf)
  assert(vim.fn.maparg("gW", "n", false, true).buffer ~= 1 and vim.fn.maparg("W", "n", false, true).buffer ~= 1)
end

T["gutter_selection_restores_mappings_on_close_and_failed_startup"] = function()
  local editor = gutter_transcript()
  local state = editor.state
  local presentation = editor.transcript_view
  editor.start(4)
  presentation.close({ preserve_buffer = true })
  assert(presentation.selection.closed and presentation.transcript.gutter_selection == nil)
  keymap.invoke("<Space>l", { mode = "x" })
  assert(editor.prior_copy_count == 1, "close did not restore prior clipboard mapping")
  editor.escape()
  local rejected = false
  local pending = require("forge.views.harness.transcript_view").open({
    session_id = state.session.id, transcript_buffer = state.transcript_buf,
    transcript_window = state.transcript_win, composer_buffer = state.composer_buf,
    is_alive = function() return true end, notice = function(message) error(message) end,
  }, function(owner, message) rejected = owner == nil and message == "fixture rejection" end)
  state.transcript_view = pending
  keymap.invoke("W")
  assert(vim.api.nvim_get_mode().mode == "n", "pending presentation admitted selection")
  editor.host:take(require("forge.rpc").active.document):fail("fixture rejection", { code = "invalid_state" })
  assert(rejected and pending.selection.closed, "rejected startup retained selection owner")
  assert(vim.fn.exists("#ForgeGutterSelection" .. state.transcript_buf) == 0,
    "rejected startup retained selection callbacks")
  wait_until(function() return pending.closed end, "rejected presentation did not close")
end

T["prompt_selection_aligns_and_copies_the_displayed_markers"] = function()
  local editor = gutter_editor()
  local clipboard = editor.clipboard
  local replica = require("forge.buffer")
  local input = require("forge.input")
  for _, indent in ipairs({ 2, 4, 6 }) do
    vim.cmd("tabnew")
    local prompt_window = vim.api.nvim_get_current_win()
    local prompt = replica.open("prompt-alignment-" .. indent)
    vim.api.nvim_set_current_win(prompt_window)
    vim.api.nvim_win_set_buf(prompt_window, prompt.buffer)
    assert(replica.apply_snapshot(prompt, { document = prompt.document, revision = 0, block = {
      { id = "prompt", text = { "● first prompt line", "second prompt line", "third prompt line" },
        metadata = { target = {}, decoration = {}, editable_region = {},
          layout = { indent = indent, marker = { text = "●", capture = "Normal" } },
          conceal = { { range = { start = { row = 0, column = 0 },
            ["end"] = { row = 0, column = #"● " } }, replacement = "", line = false, priority = 100 } },
        } },
      { id = "activity", text = { "▸ Thinking" },
        metadata = { target = {}, decoration = {}, editable_region = {},
          layout = { indent = indent, marker = { text = "▸", capture = "Normal" } },
          conceal = { { range = { start = { row = 0, column = 0 },
            ["end"] = { row = 0, column = #"▸ " } }, replacement = "", line = false, priority = 100 } },
        } },
      { id = "status", text = { "Idle" }, metadata = {
        target = {}, decoration = {}, editable_region = {}, status = { row = 0, animated = false },
      } },
    } }).kind == "Applied")
    vim.api.nvim_buf_set_extmark(prompt.buffer, vim.api.nvim_create_namespace("GutterSelectionStatusMarker"), 4, 0, {
      sign_text = "◇", sign_hl_group = "Normal",
    })
    local view = input.open(prompt, prompt_window, { margin = 0,
      columns = { signcolumn = "yes:1", statuscolumn = "%s" },
      fold_markers = true,
      conceal = { level = 3, cursor = "nvic" },
    })
    vim.cmd("normal! ggzt")
    vim.cmd("redraw!")
    local first = vim.fn.screenpos(prompt_window, 1, 1)
    local text_column = vim.api.nvim_win_get_position(prompt_window)[2] + indent
    assert(vim.api.nvim__inspect_cell(1, first.row - 1, text_column)[1] == "f",
      "prompt text does not follow its displayed marker at indent " .. indent)
    for row = 2, 3 do
      local continuation = vim.fn.screenpos(prompt_window, row, 1)
      local expected = row == 2 and "s" or "t"
      assert(vim.api.nvim__inspect_cell(1, continuation.row - 1, text_column)[1] == expected,
        "prompt continuation does not align with first-line text at indent " .. indent)
    end
    local selection = require("forge.document_selection").attach_selection(prompt, { normalize = false })
    vim.api.nvim_win_set_cursor(prompt_window, { 1, 0 })
    selection.start()
    vim.api.nvim_win_set_cursor(prompt_window, { 5, 0 })
    vim.api.nvim_exec_autocmds("CursorMoved", { buffer = prompt.buffer })
    vim.cmd("redraw!")
    for row = 1, 5 do
      local position = vim.fn.screenpos(prompt_window, row, 1)
      local left = vim.api.nvim_win_get_position(prompt_window)[2]
      for column = left, left + indent - 1 do
        assert(vim.api.nvim__inspect_cell(1, position.row - 1, column)[2].background == 0x123456,
          "timeline gutter lost Visual at indent " .. indent .. " row " .. row .. " column " .. column)
      end
      local right = left + vim.api.nvim_win_get_width(prompt_window) - 1
      assert(vim.api.nvim__inspect_cell(1, position.row - 1, right)[2].background == 0x123456,
        "whole-line selection stopped before the right edge")
    end
    keymap.invoke("<Space>l", { mode = "x" })
    local marker_indent = string.rep(" ", math.max(0, indent - 2))
    assert(clipboard.lines[1] == marker_indent .. "● first prompt line",
      "copied prompt lost its displayed marker: " .. vim.inspect(clipboard.lines))
    assert(clipboard.lines[2] == string.rep(" ", indent) .. "second prompt line",
      "copied continuation lost its indentation")
    assert(clipboard.lines[4] == marker_indent .. "▾ Thinking",
      "copied activity did not use its displayed expansion marker: " .. vim.inspect(clipboard.lines))
    assert(clipboard.lines[5] == "◇ Idle", "copy lost the displayed status sign: " .. vim.inspect(clipboard.lines))
    selection.close()
    input.close(view)
    replica.close(prompt)
  end
end
T["input_timeout"] = function()
  vim.o.columns = 130
  require("forge").setup({ harness = { provider = "mock" } })
  local picker = require("forge.views.picker")
  local approval = require("forge.views.harness.approval")
  local host = { window_list = { vim.api.nvim_get_current_win() }, control_win = vim.api.nvim_get_current_win(), closed = function() end }
  -- The picker measures elapsed countdown time with `vim.uv.hrtime` and redraws from a libuv
  -- timer. The fixture advances that clock by hand and captures the tick instead of waiting
  -- for a real second to pass.
  local original_hrtime, original_new_timer = vim.uv.hrtime, vim.uv.new_timer
  local elapsed_ns = 0
  local countdown_tick ---@type fun()?
  stub(vim.uv, "hrtime", function() return original_hrtime() + elapsed_ns end)
  stub(vim.uv, "new_timer", function()
    local timer = assert(original_new_timer())
    return {
      start = function(_, _, _, callback) countdown_tick = callback return 0 end,
      stop = function() return timer:stop() end,
      close = function() return timer:close() end,
      is_closing = function() return timer:is_closing() end,
    }
  end)
  local seconds, microseconds = vim.uv.gettimeofday()
  local deadline = seconds * 1000 + microseconds / 1000 + 62000
  approval.open({ request_id = "timeout-request", execution_kind = "managed", deadline = { expires_at_ms = deadline }, targets = {
    { target_id = "item", title = "Read", detail = "Inspect source", commands = {}, choices = { { choice_id = "deny_once", label = "Deny once" } } },
  } },vim.tbl_extend("force", host, { current = function() return true end,
    resolve = function() error("UI must not resolve the deadline") end }))
  vim.uv.new_timer = original_new_timer
  local instance = picker._state_for_test()
  local before = vim.api.nvim_buf_get_changedtick(instance.buf)
  local cursor = vim.api.nvim_win_get_cursor(instance.win)
  local function title()
    local chunks = vim.api.nvim_win_get_config(instance.win).title
    local text = {}
    for _, chunk in ipairs(chunks) do text[#text + 1] = chunk[1] end
    return table.concat(text)
  end
  assert(title():find("01:02", 1, true), title())
  assert(countdown_tick, "picker did not start its countdown timer")
  elapsed_ns = 1000 * 1000000
  countdown_tick()
  -- The tick is schedule-wrapped, so the wait only drains the scheduled redraw.
  wait_until(function() return title():find("01:01", 1, true) ~= nil end, "countdown did not redraw to 01:01", { context = title })
  vim.uv.hrtime = original_hrtime
  assert(vim.api.nvim_buf_get_changedtick(instance.buf) == before, "countdown rewrote the body")
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(instance.win), cursor), "countdown moved cursor")
  local timer = instance.timer
  picker.close(false)
  assert(timer:is_closing(), "picker timer leaked")
end

local function capability_settings(width)
  -- Headless Neovim can retain its initial window dimensions after a resize.
  stub(require("forge.views.picker.layout"), "host_bounds", function()
    return { top = 0, left = 0, width = width, height = 36, right = width, bottom = 36 }
  end)
  require("forge").setup({ harness = { provider = "mock" } })
  local client = mock_client.new()
  local picker = require("forge.views.picker")
  local rpc = require("forge.rpc")
  client:respond(rpc.host_trace_status, { level = "none" })
  client:respond(rpc.settings_get, { revision = 0, selected_provider = "mock", provider_features = {},
    resolved = { global = {}, user = {}, workspace = {} },
    layers = { global = {}, user = {}, workspace = {} }, model_catalog = { models = {}, capability = {} } })
  client:handle(rpc.utility_settings, function(request)
    request:reply({ revision = 0, settings = request.spec.params.defaults })
  end)
  client:defer(rpc.active.provider_capabilities_get)
  MiniTest.finally(function() pcall(picker.close, false) end)
  local win = vim.api.nvim_get_current_win()
  local scene = { session = { id = "orchard", provider = "mock" } }
  function scene.open()
    require("forge.views.harness.global_settings").open({ window_list = { win }, control_win = win }, {
      workspace = vim.fn.getcwd(), provider = scene.session.provider, session = scene.session, state = scene,
    })
    scene.buf = picker._state_for_test().buf
  end
  function scene.enter()
    keymap.invoke("<Up>", { buffer = scene.buf })
    keymap.invoke("<CR>", { buffer = scene.buf })
    return client:take(rpc.active.provider_capabilities_get)
  end
  scene.open()
  client:expect_no_request(rpc.active.provider_capabilities_get)
  return scene
end

local function capability_report(label)
  return {
    provider = "mock", label = label, provider_version = "1.5", revision = 8, effective_revision = 2,
    source = "binding", transport = "Orchard API",
    notice = {}, capability = {
      { id = "harvest", label = "Harvest", group = "Orchard", required = false, support = "unsupported",
        implementation = "provider", application = "immediate", reason = "Out of season" },
      { id = "sort", label = "Sort", group = "Orchard", required = false, implementation = "forge", method = "forge",
        support = { limited = { restrictions = { "checkpoint_required" } } },
        application = "idle", reason = "Sort apples by size" },
    },
  }
end

T["session capabilities explain restrictions without offering edits"] = function()
  vim.o.columns, vim.o.lines = 54, 36
  local scene = capability_settings(54)
  scene.enter():reply(capability_report("Cider"))
  wait_until(function() return buffer.find_row(scene.buf, "Out of season") end, "missing capability detail")
  eq(buffer.find_row(scene.buf, "Cider"), nil)
  assert(buffer.find_row(scene.buf, "─ Unsupported"))
  eq(keymap.find("<CR>", { buffer = scene.buf }), nil)
  eq(keymap.find("<Space>", { buffer = scene.buf }), nil)
  keymap.invoke("<Down>", { buffer = scene.buf })
  assert(buffer.find_row(scene.buf, "◐ Limited"))
  local text = buffer.text(scene.buf)
  assert(text:gsub("%s+", " "):find("checkpoint required", 1, true), text)
  eq(buffer.find_row(scene.buf, "Out of season"), nil)
  keymap.invoke("<Esc>", { buffer = scene.buf })
  keymap.invoke("<Down>", { buffer = scene.buf })
  assert(keymap.find("<CR>", { buffer = scene.buf }))
end

T["wide capabilities keep provider details beside the selected operation"] = function()
  vim.o.columns, vim.o.lines = 160, 36
  local scene = capability_settings(160)
  local first_category = assert(buffer.find_row(scene.buf, "Models"))
  local report = capability_report("Bloom")
  local sort = report.capability[2]
  sort.method = "file_scan"
  sort.application = "restart_process"
  sort.reason = "Sort apples by size."
  sort.workaround = "Reads the orchard index."
  scene.enter():reply(report)
  wait_until(function() return buffer.find_row(scene.buf, "Out of season") end, "missing details")
  eq(buffer.find_row(scene.buf, "Models"), first_category)
  keymap.invoke("<Down>", { buffer = scene.buf })
  local text = buffer.text(scene.buf)
  assert(text:match("Sort +◐ Limited +│"), text)
  local detail_lines = {}
  for _, line in ipairs(vim.split(text, "\n", { plain = true })) do
    local detail = line:match("│.-│(.*)$")
    if detail then detail_lines[#detail_lines + 1] = vim.trim(detail) end
  end
  local details = table.concat(detail_lines, " "):gsub("%s+", " ")
  for _, phrase in ipairs({ "File scan", "Restart provider process", "Sort apples by size", "Reads the orchard index", "checkpoint required" }) do
    assert(details:find(phrase, 1, true), "Missing " .. phrase .. " in right pane\n" .. text)
  end
  eq(buffer.find_row(scene.buf, "Out of season"), nil)
end

T["capability refresh follows the selected operation when rows move"] = function()
  local scene = capability_settings(100)
  scene.enter():reply(capability_report("Bloom"))
  wait_until(function() return buffer.find_row(scene.buf, "Harvest") end, "missing capabilities")
  keymap.invoke("<Down>", { buffer = scene.buf })
  keymap.invoke("<Esc>", { buffer = scene.buf })
  keymap.invoke("<Down>", { buffer = scene.buf })
  local updated = capability_report("Summer")
  updated.capability[2].label = "Grade produce"
  updated.capability[1], updated.capability[2] = updated.capability[2], updated.capability[1]
  scene.enter():reply(updated)
  wait_until(function() return buffer.find_row(scene.buf, "Grade produce") end, "missing updated capabilities")
  assert(buffer.find_row(scene.buf, "Sort apples by size"))
end

T["long capability details can scroll without changing operations"] = MiniTest.new_set({
  parametrize = { { 50 }, { 160 } },
})
T["long capability details can scroll without changing operations"]["scrolls to the end"] = function(columns)
  vim.o.columns = columns
  local scene = capability_settings(100)
  local report = capability_report("Bloom")
  local notes = {}
  for index = 1, 60 do notes[index] = ("Stored fruit in bin %d requires cooling."):format(index) end
  report.capability[1].reason = table.concat(notes, " ") .. " Endnote"
  scene.enter():reply(report)
  wait_until(function() return buffer.find_row(scene.buf, "Stored fruit") end, "missing long detail")
  eq(buffer.find_row(scene.buf, "Endnote"), nil)
  local previous
  while previous ~= buffer.text(scene.buf) do
    previous = buffer.text(scene.buf)
    keymap.invoke("<PageDown>", { buffer = scene.buf })
  end
  assert(buffer.find_row(scene.buf, "Endnote"))
  keymap.invoke("<Down>", { buffer = scene.buf })
  assert(buffer.find_row(scene.buf, "Sort apples by size"))
end

T["standalone capabilities display the workaround in a separate italic paragraph"] = function()
  vim.o.columns, vim.o.lines = 72, 36
  local client = mock_client.new()
  local report = capability_report("Bloom")
  report.source = "registration"
  local sort = report.capability[2]
  sort.implementation, sort.support, sort.method = "provider", "supported", "file_scan"
  sort.reason = "Uses the local index"
  sort.workaround = "Reads the bin labels"
  client:respond(require("forge.rpc").active.provider_capabilities_get, report)
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, false) end)
  local state = require("forge.session").new_harness_state()
  state.session = { id = "orchard", provider = "mock" }
  require("forge.views.harness.capability_picker").open({ control_win = vim.api.nvim_get_current_win() }, state)
  local buf = picker._state_for_test().buf
  wait_until(function() return buffer.find_row(buf, "─ Unsupported") end, "unsupported operation missing")
  assert(buffer.find_row(buf, "Provider defaults"))
  keymap.invoke("<Down>", { buffer = buf })
  assert(buffer.find_row(buf, "◐ Workaround"))
  assert(buffer.find_row(buf, "File scan"))
  local detail = assert(buffer.find_row(buf, "Uses the local index"))
  local note = assert(buffer.find_row(buf, "Reads the bin labels"))
  eq(note, detail + 2)
  local namespace = vim.api.nvim_get_namespaces().ForgePicker
  local marks = vim.api.nvim_buf_get_extmarks(buf, namespace, { note - 1, 0 }, { note, 0 }, { details = true })
  assert(vim.iter(marks):any(function(mark)
    local group = mark[4].hl_group
    return group and vim.api.nvim_get_hl(0, { name = group, link = false }).italic == true
  end))
end

T["main tool isolation distinguishes provider enforcement, emulation and disabled isolation"] = function()
  vim.o.columns = 160
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, false) end)
  for _, case in ipairs({
    { method = "native", support = "supported", expected = "Native" },
    { method = "forge", support = "supported", expected = "Forge emulation" },
    { method = "forge", support = { limited = { restrictions = { "attributed_calls_only" } } },
      expected = "◐ Limited" },
    { support = "unsupported", unavailable = "disabled", expected = "─ Disabled" },
  }) do
    local client = mock_client.new()
    local report = capability_report("Bloom")
    report.capability = { {
      id = "main_tool_isolation", label = "Main tool isolation", group = "Tool access",
      implementation = "provider", method = case.method, support = case.support,
      unavailable = case.unavailable, application = "immediate", reason = "Restrict tool access",
    } }
    client:respond(require("forge.rpc").active.provider_capabilities_get, report)
    local state = require("forge.session").new_harness_state()
    state.session = { id = "orchard", provider = "mock" }
    require("forge.views.harness.capability_picker").open({ control_win = vim.api.nvim_get_current_win() }, state)
    local buf = picker._state_for_test().buf
    wait_until(function() return buffer.find_row(buf, case.expected) end, "missing " .. case.expected)
    assert(buffer.find_row(buf, "Main tool isolation"))
    if type(case.support) == "table" then
      assert(buffer.text(buf):gsub("%s+", " "):find("identified child calls only", 1, true))
    end
    picker.close(false)
  end
end

T["a delayed capability reply cannot replace a new session's discovery error"] = function()
  local errors = notify.capture({ notifications = true })
  local scene = capability_settings(100)
  local previous = scene.enter()
  require("forge.views.picker").close(false)
  scene.session = { id = "market", provider = "other" }
  scene.open()
  scene.enter():fail("Catalog unavailable")
  previous:reply(capability_report("Orchard"))
  local drained = false
  vim.schedule(function() drained = true end)
  wait_until(function() return drained end, "capability callbacks did not run")
  assert(buffer.find_row(scene.buf, "Catalog unavailable"))
  eq(buffer.find_row(scene.buf, "Harvest"), nil)
  assert(vim.tbl_contains(errors:messages(), "Catalog unavailable"))
end

local function workspace_settings(category)
  vim.o.columns = 130
  require("forge").setup({ harness = { provider = "mock" } })
  local picker = require("forge.views.picker")
  local settings = require("forge.views.harness.settings")
  local host = { window_list = { vim.api.nvim_get_current_win() }, control_win = vim.api.nvim_get_current_win(), closed = function() end }
  local configured = { id = "garden-settings", provider = "mock", approval_timeout = { amount = 10, unit = "m" } }
  local state = { session = configured }
  local fixture = { configured = configured, count = 0 }
  local rpc = require("forge.rpc")
  local client = mock_client.new()
  client:respond(rpc.host_trace_status, { level = "none" })
  local layer = { approval_timeout = { amount = 10, unit = "m" } }
  client:handle(rpc.settings_get, function(request)
    request:reply({ revision = fixture.count, selected_provider = "mock", provider_features = {},
      resolved = { global = {}, user = {}, workspace = layer },
      layers = { global = {}, user = {}, workspace = layer }, model_catalog = { models = {}, capability = {} } })
  end)
  client:handle(rpc.utility_settings, function(request)
    request:reply({ revision = 0, settings = request.spec.params.defaults })
  end)
  client:handle(rpc.settings_update, function(request)
    local value = request.spec.params.desired
    eq(request.spec.params.scope, "workspace")
    fixture.count = fixture.count + 1
    local function complete(applied)
      if applied then
        layer = vim.deepcopy(value)
        for key, entry in pairs(value) do configured[key] = entry end
        request:reply({ revision = fixture.count })
      else
        request:fail("fixture write failure")
      end
    end
    if fixture.defer then fixture.complete = complete else complete(true) end
  end)
  function fixture.select(id)
    local current = picker._state_for_test()
    local page = require("forge.views.picker.state").page(current.state, current.spec)
    for index, option in ipairs(page.option_list) do
      if option.id == id then
        fixture.label = option.label
        current.state.selected_index_by_page[page.id] = index
        picker.update(current.spec)
        return option.fields[1]
      end
    end
    error("missing setting " .. id)
  end
  MiniTest.finally(function() pcall(picker.close, false) end)
  require("forge.views.harness.global_settings").open(host, {
    workspace = state.session.workspace or vim.fn.getcwd(), provider = state.session.provider, session = state.session, state = state,
  })
  local bindings = { buffer = picker._state_for_test().buf }
  keymap.invoke("<S-Tab>", bindings)
  wait_until(function()
    local spec = picker._state_for_test().spec
    return spec.page_list[spec.initial_page].id == "workspace"
  end, "workspace settings did not finish loading")
  local spec = picker._state_for_test().spec
  local categories = spec.page_list[spec.initial_page].category_list
  local index = vim.fn.index(categories, category)
  assert(index >= 0, "missing category " .. category)
  for _ = 1, index do keymap.invoke("<Down>", bindings) end
  keymap.invoke("<CR>", bindings)
  return fixture, bindings
end

T["workspace display settings toggle timeline following from its enabled default"] = function()
  local fixture, bindings = workspace_settings("System")
  eq(fixture.select("auto-scroll-timeline").value, true)
  keymap.invoke("<Space>", bindings)
  eq(fixture.configured.auto_scroll_timeline, false)
  eq(fixture.select("auto-scroll-timeline").value, false)
end

T["workspace tool settings save LSP to the workspace defaults"] = function()
  local fixture, bindings = workspace_settings("Tools")
  eq(fixture.select("lsp-tools").value, true)
  keymap.invoke("<Space>", bindings)
  eq(fixture.configured.lsp_tools, false)
  eq(fixture.select("lsp-tools").value, false)
end

local function timeout_editor(id)
  local timeout, bindings = workspace_settings("Permissions")
  function timeout.open()
    timeout.select(id)
    keymap.invoke("<CR>", bindings)
    timeout.editor = assert(require("forge.views.picker")._state_for_test().field_editor)
  end
  function timeout.press(key)
    keymap.invoke(key, { buffer = timeout.editor.buffer })
  end
  function timeout.shown() return buffer.line(timeout.editor.buffer, 1) end
  timeout.open()
  return timeout
end

T["cancel_timeout_edit_keeps_original_duration"] = function()
  local timeout = timeout_editor("approval_timeout")
  assert(timeout.shown() == "10m" and not vim.bo[timeout.editor.buffer].modifiable)
  timeout.press("<Up>")
  assert(timeout.shown() == "11m")
  timeout.press("<Down>")
  assert(timeout.shown() == "10m")
  timeout.press("<Esc>")
  assert(timeout.count == 0 and timeout.configured.approval_timeout.amount == 10, "cancel saved the draft")
end

T["approval_timeout_steps_down_to_fifteen_seconds"] = function()
  local timeout = timeout_editor("approval_timeout")
  for minute = 9, 2, -1 do
    timeout.press("<Down>")
    assert(timeout.shown() == minute .. "m")
  end
  for _, label in ipairs({ "60s", "45s", "30s", "15s", "15s" }) do
    timeout.press("<Down>")
    assert(timeout.shown() == label, "incorrect lower-bound step: " .. timeout.shown())
  end
  assert(timeout.count == 0, "stepping saved before confirmation")
  timeout.press("<CR>")
  assert(timeout.count == 1 and timeout.configured.approval_timeout.amount == 15 and timeout.configured.approval_timeout.unit == "s")
end

T["approval_timeout_steps_up_to_sixty_minutes"] = function()
  local timeout = timeout_editor("approval_timeout")
  local choices = require("forge.views.harness.duration").choices()
  assert(#choices == 63)
  for index = vim.fn.index(choices, "10m") + 2, #choices do
    timeout.press("<Up>")
    assert(timeout.shown() == choices[index], "incorrect increment at " .. choices[index])
  end
  timeout.press("<Up>")
  assert(timeout.shown() == "60m", "maximum wrapped or exceeded 60 minutes")
  timeout.press("<CR>")
  assert(timeout.count == 1 and timeout.configured.approval_timeout.amount == 60 and timeout.configured.approval_timeout.unit == "m")
end

T["pending_timeout_rejects_input_until_retry"] = function()
  local timeout = timeout_editor("approval_timeout")
  timeout.press("<Down>")
  timeout.press("<CR>")
  assert(timeout.count == 1 and timeout.configured.approval_timeout.amount == 9 and timeout.configured.approval_timeout.unit == "m")
  timeout.defer = true
  timeout.open()
  timeout.press("<Down>")
  assert(timeout.shown() == "8m")
  timeout.press("<CR>")
  timeout.press("<Up>")
  timeout.press("<Esc>")
  assert(timeout.editor.pending and timeout.shown() == "8m" and timeout.count == 2, "pending choice changed or closed")
  timeout.complete(false)
  assert(not timeout.editor.pending and not vim.bo[timeout.editor.buffer].modifiable, "failed choice save enabled free text")
  timeout.press("<Down>")
  assert(timeout.shown() == "7m")
  timeout.press("<CR>")
  timeout.complete(true)
  assert(timeout.count == 3 and timeout.configured.approval_timeout.amount == 7 and not require("forge.views.picker")._state_for_test().field_editor)
end

T["tool_timeout_saves_independently_of_approval_timeout"] = function()
  local timeout = timeout_editor("tool_timeout")
  eq(timeout.label, "Execution timeout")
  eq(timeout.shown(), "10m")
  timeout.press("<Up>")
  timeout.press("<CR>")
  assert(timeout.count == 1 and timeout.configured.tool_timeout.amount == 11 and timeout.configured.tool_timeout.unit == "m",
    "execution deadline was not saved through the timeout editor")
  eq(timeout.configured.approval_timeout.amount, 10)
end

T["model_pins"] = function()
local pins = require("forge.views.harness.model_pins")
local model_picker = require("forge.views.harness.model_picker")
local picker = require("forge.views.picker")
local picker_state = require("forge.views.picker.state")
local confirmed
local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
local rpc = require("forge.rpc")
local host = mock_client.new()
host:defer(rpc.provider_model_pin_list)
host:defer(rpc.provider_model_pin_set)
local request_list = host.requests
local function selected()
  local instance = picker._state_for_test()
  return picker_state.selected_option(instance.state, instance.spec)
end
local source = {
  { id = "older", reasoning = { "low", "high" }, default_reasoning = "low" },
  { id = "newer", reasoning = { "low", "high" }, default_reasoning = "low" },
  { id = "third" },
}
local function load_pins(current, is_current, on_close)
  model_picker.open({ host = { win = vim.api.nvim_get_current_win() }, model_list = source,
    provider = "fixture_alpha", current_model = current, is_current = is_current,
    on_confirm = function(config) confirmed = config end, on_close = on_close })
  local read = host:take(rpc.provider_model_pin_list)
  eq({ read.spec.method, read.spec.params.provider }, { "provider.model.pin.list", "fixture_alpha" })
  eq(picker._state_for_test().spec.page_list[1].option_list, {})
  return read
end
local function first()
  return picker._state_for_test().spec.page_list[1].option_list[1]
end
do
  require("forge").setup({ harness = { provider = "mock" } })
  load_pins("newer"):reply({})
  assert(selected().id == "newer" and first().id == "older")
  keymap.invoke("<Right>")
  assert(selected().value.picker_reasoning == "high")
  keymap.invoke("p")
  local write = host:take(rpc.provider_model_pin_set)
  assert(write.spec.method == "provider.model.pin.set" and write.spec.params.model == "newer" and write.spec.params.pinned)
  local count = #request_list
  keymap.invoke("p")
  assert(#request_list == count, "pin writes overlapped")
  assert(first().id == "older", "unacknowledged pin changed ordering")
  write:reply({ "newer" })
  eq({ first().id, first().pinned, first().columns[1] }, { "newer", true, "newer" })
  assert(selected().id == "newer" and selected().value.picker_reasoning == "high")
  assert(confirmed == nil, "pinning configured the model")
  keymap.invoke("p")
  write = host:take(rpc.provider_model_pin_set)
  write:fail("database failure")
  assert(#errors == 1 and errors[1].message:find("database failure", 1, true))
  assert(first().id == "newer" and pins.get("fixture_alpha").newer)
  keymap.invoke("p")
  write = host:take(rpc.provider_model_pin_set)
  write:reply({})
  assert(first().id == "older" and selected().id == "newer", "unpin lost the original order or selection")
  eq(selected().pinned, false)
  keymap.invoke("p")
  write = host:take(rpc.provider_model_pin_set)
  picker.close()
  load_pins("third"):reply({})
  write:reply({ "newer" })
  assert(first().id == "older" and selected().id == "third", "late response updated a replacement picker")
  picker.close()
  local current = true
  load_pins("third", function() return current end):reply({ "newer" })
  keymap.invoke("p")
  write = host:take(rpc.provider_model_pin_set)
  current = false
  write:reply({ "newer", "third" })
  assert(first().id == "newer", "provider-stale response changed the picker")
  assert(pins.get("fixture_alpha").third, "successful stale write was not retained")
  picker.close()

  local receive_pins = load_pins("third")
  picker.open({ owner = "replacement", page_list = { { id = "replacement", option_list = {} } } })
  receive_pins:reply({ "third" })
  eq(picker.is_open("replacement"), true)
  picker.close()

  local closed = false
  load_pins("third", nil, function() closed = true end):fail("pin read failed")
  eq(picker.is_open(), false)
  eq(closed, true)
  eq(errors[#errors].message, "Failed to load Harness model pins: pin read failed")

  pins.refresh("fixture_alpha", function(_, pin_error) assert(not pin_error) end)
  local read = host:take(rpc.provider_model_pin_list)
  pins.set("fixture_alpha", "older", true, function(_, pin_error) assert(not pin_error) end)
  host:take(rpc.provider_model_pin_set):reply({ "older" })
  read:reply({ "third" })
  assert(pins.get("fixture_alpha").older and not pins.get("fixture_alpha").third, "late read replaced a newer write")

  local state = require("forge.session").harness
  state.session = { id = "pin-suggestions", provider = "fixture_alpha" }
  state.model_provider, state.model_list = "fixture_alpha", source
  local commands = require("forge.views.harness.suggestions.prompt_commands").new()
  buffer.set(0, { "/model " })
  vim.o.virtualedit = "onemore"
  vim.api.nvim_win_set_cursor(0, { 1, 7 })
  local items
  commands:get_completions({}, function(result) items = result.items end)
  eq(items[1].label, "older")

  pins.set("fixture_alpha", "third", true, function(_, pin_error) assert(not pin_error) end)
  host:take(rpc.provider_model_pin_set):reply({ "third" })
  commands:get_completions({}, function(result) items = result.items end)
  eq(items[1].label, "third")
  eq(items[1].sortText, "000001")
  eq(state.model_list[1].id, "older")
end
end
local function session_broker()
  local builder = require("forge.builder")
  local client = require("forge.client")
  local forge = require("forge")
  local session = require("forge.session")
  local broker = { initialize_count = 0, session_new_count = 0 }
  local session_sequence = 0
  local snapshot_by_id = {}

  local function snapshot(name)
    session_sequence = session_sequence + 1
    local result = {
      session = {
        id = "session-" .. session_sequence,
        name = name or "",
        workspace = vim.fn.getcwd(),
        provider = "mock",
        model = "mock-model",
        provider_label = "Mock CLI",
        resolved_model = "mock-model",
        effort = "low",
        approval_mode = "ask",
        native_fork = false,
        native_compact = true,
      },
      interaction = {},
      timeline = {},
      capability = { native_fork = false, native_compact = true },
      no_checkpoint = false,
      artifact = {},
      approval = {},
      agent = { definition = {}, run = {}, turn = {} },
    }
    snapshot_by_id[result.session.id] = result
    return result
  end

  local function emit(options, message)
    options.stdout(nil, vim.json.encode(message) .. "\n")
  end

  local function mock_launcher(_, options, _)
    local process = {}
    function process:write(payload)
      local request = vim.json.decode(vim.trim(payload))
      if request.method == "host.transport.consumed" then return end
      if request.method == "host.initialize" then
        emit(options, { id = request.id, result = { protocol_version = require("forge.protocol").VERSION,
          provider_registry = dofile("nvim/plugins/forge/tests/support/provider_catalog.lua").registry() } })
      elseif request.method == "git.initialize" then
        emit(options, { id = request.id, result = { state = "bypassed" } })
      elseif request.method == "text.initialize" then
        emit(options, { id = request.id, result = {} })
      elseif request.method == "session.active.input.get" then
        emit(options, { id = request.id, result = { revision = 0, messages = {} } })
      elseif request.method == "session.active.state.get" then
        emit(options, { id = request.id, result = assert(snapshot_by_id[request.session_id]) })
      elseif request.method == "session.initialize" then
        broker.initialize_count = broker.initialize_count + 1
        broker.initialize_request = request
        local initialized = request.params.session_id and assert(snapshot_by_id[request.params.session_id])
          or snapshot(request.params.new_session_name)
        emit(options, { id = request.id, result = request.params.attachment and mock_client.attachment(request.params, initialized) or initialized })
      elseif request.method == "session.new" then
        broker.session_new_count = broker.session_new_count + 1
        if request.params.name == "fail" then
          emit(options, { id = request.id, error = { code = "request_failed", message = "mock new-session failure" } })
        else
          emit(options, { id = request.id, result = mock_client.attachment(request.params, snapshot(request.params.name)) })
        end
      elseif request.method == "session.resume" then
        emit(options, { id = request.id, result = mock_client.attachment(request.params, assert(snapshot_by_id[request.params.session_id])) })
      elseif request.method == "session.active.document" then
        emit(options, { id = request.id, result = { status = { document = request.params.document .. ":status", revision = 0, block = {} }, patch = {} } })
      elseif request.method == "host.trace.configure" then
        emit(options, { id = request.id, result = { level = request.params.level } })
      elseif request.method == "host.shutdown" then
        emit(options, { id = request.id, result = { shutdown = true } })
      else
        error("unexpected Harness request: " .. request.method)
      end
    end
    function process:kill() end
    return process
  end

  MiniTest.finally(function()
    pcall(client._host_reset_for_test)
  end)
  stub(builder, "acquire_executable", function(callback)
    callback({ path = "mock-forge", release = function() end })
  end)
  forge.setup({ diff_logging = false, log_level = "none", harness = { provider = "mock" } })
  client._host_set_launcher_for_test(mock_launcher)

  broker.baseline_tab_count = vim.fn.tabpagenr("$")
  broker.original_tab = vim.api.nvim_get_current_tabpage()
  function broker.close_panes()
    local state = session.harness
    vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(state.timeline_tab))
  end
  function broker.open()
    local expected = "session-" .. (session_sequence + 1)
    forge.new_harness_session()
    wait_until(function() return session.harness.session and session.harness.session.id == expected end,
      "session.new did not open " .. expected)
    return session.harness
  end
  return broker, session
end

T["the artifact shortcut opens pending review before status renders and after pause"] = function()
  local state = session_broker().open()
  local opened = {}
  stub(require("forge.rpc").session, "plan_get", function(session_id, params, reply)
    eq(session_id, state.session.id)
    eq(params, { plan_id = "harvest" })
    reply({ id = params.plan_id })
  end)
  stub(require("forge.views.plan_review"), "open", function(plan) table.insert(opened, plan.id) end)
  state.status = { kind = "awaiting_plan_review", plan_id = "harvest", revision = 2 }
  keymap.invoke("<leader>p", { window = state.transcript_win })
  eq(opened, { "harvest" })
  state.status = { kind = "paused" }
  state.active_plan = { id = "harvest", state = "awaiting_review" }
  keymap.invoke("<leader>p", { window = state.composer_win })
  eq(opened, { "harvest", "harvest" })
end

T["enter on revision feedback opens the archived plan and targets its message"] = function()
  local state = session_broker().open()
  local action = { kind = "plan_review", plan_id = "orchard", revision = 3,
    thread_id = "layout-discussion", reply_index = 2 }
  stub(state.transcript_view, "activate", function(receive) receive(action) end)
  local request, destination
  stub(require("forge.rpc").session, "plan_get", function(session_id, params, reply)
    request = { session_id, params }
    reply({ id = params.plan_id, historical_revision = params.revision })
  end)
  stub(require("forge.views.plan_review"), "open", function(plan, options)
    destination = { plan.historical_revision, options.target }
  end)
  keymap.invoke("<CR>", { window = state.transcript_win })
  eq(request, { state.session.id, { plan_id = "orchard", revision = 3 } })
  eq(destination, { 3, action })
end

T["new"] = function()
  local broker = session_broker()
  local first = broker.open()
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count + 1,
    { fail_reason = "cold ForgeHarnessNew should open a new tab" })
  eq(broker.initialize_count, 1, { fail_reason = "cold ForgeHarnessNew should initialize one broker" })
  eq(broker.session_new_count, 0, { fail_reason = "cold ForgeHarnessNew should create the session during initialization" })
  eq(broker.initialize_request.params.new_session_name, "")
  eq(first.timeline_tab ~= broker.original_tab, true)
  local second = broker.open()
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count + 2,
    { fail_reason = "warm ForgeHarnessNew should open another tab" })
  eq(broker.initialize_count, 1, { fail_reason = "warm ForgeHarnessNew should reuse the running broker" })
  eq(broker.session_new_count, 1, { fail_reason = "warm ForgeHarnessNew should create one broker session" })
  eq(second.timeline_tab ~= first.timeline_tab, true)
end

T["interactive_empty_startup_opens_status_before_harness"] = function()
  local broker, session = session_broker()
  local original_buffer = vim.api.nvim_get_current_buf()
  stub(package.loaded, "lazy", { load = function() end })
  local status_tab
  stub(require("forge"), "open", function()
    vim.cmd.tabnew()
    status_tab = vim.api.nvim_get_current_tabpage()
    vim.bo.filetype = "ForgeStatus"
  end)
  require("plugins.forge")[1].init()
  -- BufEnter can mark an empty Windows buffer modified by changing its line endings.
  vim.bo.modified = true
  vim.api.nvim_exec_autocmds("VimEnter", { group = "ForgeHarnessStartup" })
  eq(broker.session_new_count, 0)
  vim.api.nvim_exec_autocmds("UIEnter", { group = "ForgeHarnessStartup" })
  vim.api.nvim_exec_autocmds("UIEnter", { group = "ForgeHarnessStartup" })
  wait_until(function() return session.harness.session ~= nil end, "Startup did not create a session")
  eq(broker.session_new_count, 0)
  eq(broker.initialize_request.params.new_session_name, "")
  eq(vim.api.nvim_list_tabpages(), { assert(status_tab), broker.original_tab })
  eq(vim.api.nvim_buf_get_name(session.harness.transcript_buf), "Harness://" .. session.harness.session.id)
  eq(vim.api.nvim_get_current_tabpage(), status_tab)
  eq(vim.api.nvim_buf_is_valid(original_buffer), false)
end

T["interactive_startup_outside_git_keeps_the_default_tab"] = function()
  vim.cmd.cd(temp.directory("outside-git"))
  local probed = false
  stub(vim.fn, "executable", function() return 1 end)
  stub(vim, "system", function(arguments, _, callback)
    eq(arguments, { "git", "rev-parse", "--git-dir" })
    probed = true
    callback({ code = 128 })
  end)
  local original_tab = vim.api.nvim_get_current_tabpage()
  local original_buffer = vim.api.nvim_get_current_buf()
  local loaded = false
  stub(package.loaded, "lazy", { load = function() loaded = true end })
  require("plugins.forge")[1].init()
  vim.api.nvim_exec_autocmds("UIEnter", { group = "ForgeHarnessStartup" })
  isolation.drain_scheduled_work()
  eq(probed, true)
  eq(loaded, false)
  eq(vim.api.nvim_list_tabpages(), { original_tab })
  eq(vim.api.nvim_get_current_buf(), original_buffer)
end

T["interactive_startup_accepts_a_repository_without_a_dot_git_marker"] = function()
  local workspace = temp.directory("bare-startup")
  vim.cmd.cd(workspace)
  local startup_directory = vim.fn.getcwd()
  stub(vim.fn, "executable", function() return 1 end)
  stub(vim, "system", function(arguments, options, callback)
    eq(arguments, { "git", "rev-parse", "--git-dir" })
    eq(options.cwd, startup_directory)
    callback({ code = 0, stdout = ".\n" })
  end)
  stub(package.loaded, "lazy", { load = function() end })
  stub(require("forge"), "open", function() vim.cmd.tabnew() end)
  local opened = false
  stub(require("forge.views.harness"), "new_session", function() opened = true end)
  require("plugins.forge")[1].init()
  vim.api.nvim_exec_autocmds("UIEnter", { group = "ForgeHarnessStartup" })
  isolation.drain_scheduled_work()
  eq(opened, true)
  local tabs = vim.api.nvim_list_tabpages()
  eq(#tabs, 2)
  eq(vim.api.nvim_get_current_tabpage(), tabs[1])
end

T["interactive_startup_after_stdin_keeps_the_buffer"] = function()
  local broker = session_broker()
  stub(package.loaded, "lazy", { load = function() end })
  require("plugins.forge")[1].init()
  vim.api.nvim_exec_autocmds("StdinReadPost", { group = "ForgeHarnessStartup" })
  vim.api.nvim_exec_autocmds("UIEnter", { group = "ForgeHarnessStartup" })
  eq(broker.session_new_count, 0)
  eq(vim.api.nvim_list_tabpages(), { broker.original_tab })
end

T["composer_completes_and_activates_current_session"] = function()
  local broker, session = session_broker()
  local first = broker.open()
  vim.api.nvim_set_current_win(first.composer_win)
  buffer.set(first.composer_buf, { "/a" })
  vim.api.nvim_win_set_cursor(first.composer_win, { 1, 1 })
  local suggestions
  require("forge.views.harness.suggestions.prompt_commands").new():get_completions({}, function(result)
    suggestions = vim.tbl_map(function(item) return item.label end, result.items)
  end)
  wait_until(function() return suggestions ~= nil end, "Harness commands did not complete")
  assert(vim.tbl_contains(suggestions, "/activate") and vim.tbl_contains(suggestions, "/deactivate"))
  buffer.set(first.composer_buf, { "/activate" })
  keymap.invoke("<C-s>", { mode = "i", window = first.composer_win })
  wait_until(function() return session.active_session_id() == first.session.id end, "composer did not activate its session")
end

T["switching_active_session_updates_both_winbars"] = function()
  local broker, session = session_broker()
  local first = broker.open()
  keymap.invoke("<leader>a", { window = first.transcript_win })
  local second = broker.open()
  eq(session.active_session_id(), first.session.id)
  local function winbar_text(state)
    return vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
      { use_winbar = true, winid = state.transcript_win, maxwidth = 300 }).str
  end
  local function marked_active(state) return winbar_text(state):match("%f[%a]active%f[%A]") ~= nil end
  keymap.invoke("<leader>a", { window = second.composer_win })
  eq(session.active_session_id(), second.session.id)
  eq(vim.api.nvim_get_current_win(), second.composer_win)
  eq({ marked_active(first), marked_active(second) }, { false, true },
    { fail_reason = vim.inspect({ winbar_text(first), winbar_text(second) }) })
  keymap.invoke("<leader>a", { window = second.transcript_win })
  eq(session.active_session_id(), nil)
  eq(marked_active(second), false)
  keymap.invoke("<leader>a", { window = first.transcript_win })
  eq(marked_active(first), true)
  keymap.invoke("<leader>a", { window = first.composer_win })
  eq(session.active_session_id(), nil)
  eq(marked_active(first), false)
end

T["active_session_footer_pulses_beside_the_model_while_working"] = function()
  local session = require("forge.session")
  local status = { kind = "working", running_tool = "Read", reasoning_summary = "**Planning**" }
  local state = { status = status, status_thoughts = true }
  local now = 0
  stub(vim.uv, "now", function() return now end)
  session.activate_session("footer", "Model 50%")
  stub(session.harness_by_id, "footer", state)
  stub(package.loaded, "noice", { api = { status = { message = {} } } })
  local render
  stub(package.loaded, "lualine", { setup = function(options) render = options.sections.lualine_x[1] end })
  require("forge.infra.highlights").setup()
  require("plugins.lualine")[1].config()
  local component = { get_default_hl = function() return "%#StatusLine#" end }

  local dim = vim.api.nvim_eval_statusline(render(component), { highlights = true })
  now = 800
  local bright = vim.api.nvim_eval_statusline(render(component), { highlights = true })
  eq(dim.str, "◉ Model 50%")
  eq(bright.str, dim.str)
  eq(dim.highlights[1].group, "ForgeHarnessProgress0")
  eq(bright.highlights[1].group, require("forge.infra.highlights").progress_marker(now))
  eq(bright.highlights[1].group ~= dim.highlights[1].group, true)
  eq(bright.highlights[2].group, "StatusLine")
  status.kind = "idle"
  eq(vim.api.nvim_eval_statusline(render(component), {}).str, "Model 50%")
end

T["active_session_reopens_after_its_tab_closes"] = function()
  local broker, session = session_broker()
  local first = broker.open()
  keymap.invoke("<leader>a", { window = first.transcript_win })
  broker.close_panes()
  eq(session.active_session_id(), first.session.id)
  assert(session.active_session_status())
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count, { fail_reason = "closing Harness timelines should restore the baseline" })
  require("forge.views.harness").open_active()
  wait_until(function() return vim.api.nvim_get_current_win() == first.composer_win
    and not first.initial_snapshot_pending end, "Harness did not reopen the active session")
  eq(first.session.id, "session-1")
  keymap.invoke("<Tab>", { window = first.composer_win })
  eq(vim.api.nvim_get_current_win(), first.transcript_win)
  keymap.invoke("<leader>a", { window = first.composer_win })
  eq(session.active_session_id(), nil)
end

T["oa_creates_a_fresh_session_from_the_active_timeline"] = function()
  local broker, session = session_broker()
  local open_harness = assert(vim.iter(require("plugins.forge")[1].keys):find(function(mapping)
    return mapping[1] == "oa"
  end))
  require("plugins.forge")[1].config(nil, { diff_logging = false, log_level = "none", harness = { provider = "mock" } })
  vim.keymap.set("n", open_harness[1], open_harness[2])
  local first = broker.open()
  keymap.invoke("<leader>a", { window = first.transcript_win })
  vim.cmd("$tabnew")
  local tabs = vim.api.nvim_list_tabpages()
  vim.api.nvim_set_current_tabpage(first.timeline_tab)
  keymap.feed("oa")
  wait_until(function() return session.harness.session and session.harness.session.id == "session-2" end,
    "oa did not open the fresh session")
  tabs[#tabs + 1] = session.harness.timeline_tab
  eq(vim.api.nvim_list_tabpages(), tabs)
  eq(broker.session_new_count, 1)
  eq(session.active_session_id(), first.session.id)
end

T["oa_reuses_an_empty_unnamed_tab"] = function()
  local _, session = session_broker()
  local plugin = require("plugins.forge")[1]
  plugin.config(nil, { diff_logging = false, log_level = "none", harness = { provider = "mock" } })
  local mapping = assert(vim.iter(plugin.keys):find(function(key) return key[1] == "oa" end))
  vim.keymap.set("n", mapping[1], mapping[2])
  vim.cmd.tabnew()
  local tab = vim.api.nvim_get_current_tabpage()
  local window = vim.api.nvim_get_current_win()
  local tab_count = #vim.api.nvim_list_tabpages()
  vim.bo.modified = true
  keymap.feed("oa")
  wait_until(function() return session.harness.session and session.harness.session.id == "session-1" end,
    "oa did not open a fresh session")
  eq(#vim.api.nvim_list_tabpages(), tab_count)
  eq(session.harness.timeline_tab, tab)
  eq(session.harness.transcript_win, window)
end

T["rename_shortcut_confirms_explicit_and_blank_names"] = function()
  local broker = session_broker()
  local state = broker.open()
  local names = {}
  stub(require("forge.views.harness.session_name"), "rename", function(target, name)
    eq(target.session.id, state.session.id)
    names[#names + 1] = name
  end)
  buffer.set(state.composer_buf, { "Unsent draft" })
  keymap.invoke("<leader>g", { window = state.transcript_win })
  eq(vim.api.nvim_win_get_config(0).height, 1)
  buffer.set(vim.api.nvim_get_current_buf(), { "Release notes" })
  keymap.invoke("<CR>", { mode = "i" })
  eq(vim.api.nvim_get_current_win(), state.transcript_win)

  keymap.invoke("<leader>g", { window = state.composer_win })
  keymap.invoke("<C-s>", { mode = "i" })
  eq(vim.api.nvim_get_current_win(), state.composer_win)
  eq(names, { "Release notes", "" })
  eq(buffer.lines(state.composer_buf), { "Unsent draft" })
end

T["aside_shortcut_preserves_the_draft_as_the_question"] = function()
  local broker = session_broker()
  local state = broker.open()
  state.capability = { live_fork = true, native_fork = false }
  buffer.set(state.composer_buf, { "What changed?", "Include the tests." })
  keymap.invoke("<leader>b", { window = state.transcript_win })
  eq(vim.api.nvim_get_current_win(), state.composer_win)
  eq(buffer.lines(state.composer_buf), { "/btw What changed?", "Include the tests." })
  keymap.invoke("<leader>b", { window = state.composer_win })
  eq(buffer.lines(state.composer_buf), { "/btw What changed?", "Include the tests." })
end

T["broker_creates_new_session_after_last_timeline_closes"] = function()
  local broker = session_broker()
  broker.open()
  broker.close_panes()
  broker.open()
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count + 1,
    { fail_reason = "ForgeHarnessNew after closing every timeline should open a new tab" })
  eq(broker.session_new_count, 1, { fail_reason = "ForgeHarnessNew after tab closure should reuse the running broker" })
end

T["failed_session_replacement_keeps_current_tab"] = function()
  local broker, session = session_broker()
  broker.open()
  local successful_tab = session.harness.timeline_tab
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  require("forge.views.harness").new_session("fail", { open_mode = "current" })
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count + 1,
    { fail_reason = "a failed current-tab replacement should not add a tab" })
  wait_until(function()
    return vim.tbl_contains(errors:messages(), "mock new-session failure")
  end, "a failed ForgeHarnessNew should report its failure")
  eq(session.harness.session.id, "session-1",
    { fail_reason = "a failed ForgeHarnessNew should preserve the current session" })
  eq(session.harness.timeline_tab, successful_tab)
  assert(vim.api.nvim_tabpage_is_valid(successful_tab),
    "a failed ForgeHarnessNew should preserve the previously active timeline")
end

T["repeated_harness_open_focuses_existing_tab"] = function()
  local broker, session = session_broker()
  local forge = require("forge")
  broker.open()
  broker.close_panes()
  forge.open_harness()
  wait_until(function()
    return session.harness.session and session.harness.initial_snapshot_pending == nil
  end, "ForgeHarness should reopen the retained session")
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count + 1,
    { fail_reason = "ForgeHarness should reopen in a new tab" })
  eq(session.harness.timeline_tab ~= broker.original_tab, true)
  forge.open_harness()
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count + 1,
    { fail_reason = "repeated ForgeHarness should focus the existing tab" })
end
T["prompt_lifecycle"] = function()
local state = require("forge.session").harness
local rpc = require("forge.rpc")
local client = mock_client.new()
local input = require("forge.views.harness.input_state")
local submission = require("forge.views.harness.prompt_submission")
local host = dofile("nvim/plugins/forge/tests/support/input.lua").new(state, client)
local controls = {}
local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
require("forge.views.harness.agent_picker").refresh = function() end
require("forge.views.harness.winbar").render = function() end
require("forge.views.harness.winbar").refresh = function() end
require("forge.views.harness.commands").attach_transcript = function() end
state.session = { id = "prompt-lifecycle", provider = "mock" }
state.capability = { native_steer = true }
state.composer_buf = buffer.scratch()
state.queue, state.pending_steer = {}, {}
local current = true
state.transcript_view = {
  capture_prompt = function()
    return { buffer = state.composer_buf, document = "original", is_current = function() return current end }
  end,
  sync = function() assert(current, "submission refreshed a retired transcript") end,
}
client:handle(rpc.active.state_get, function(request)
  request:reply({ session = state.session, capability = state.capability,
    status = { kind = "idle" }, runtime_epoch = state.runtime_epoch })
end)
for _, operation in ipairs({ rpc.active.turn_cancel, rpc.active.command_apply }) do
  client:handle(operation, function(request) controls[#controls + 1] = request end)
end
input.attach(state, function() end)
local function compose(text)
  buffer.set(state.composer_buf, vim.split(text, "\n", { plain = true }))
end
local function composer_text() return buffer.text(state.composer_buf) end
---@param text string
---@return {id: string, text: string, delivery?: string}?
local function retained_message(text)
  for _, messages in ipairs({ state.queue, state.pending_steer, state.pending_submit }) do
    for _, message in ipairs(messages or {}) do
      if type(message) == "table" then
        ---@cast message {id: string, text: string, delivery?: string}
        if message.text == text then
          assert(type(message.id) == "string", "fixture host message requires its original input identity")
          return message
        end
      end
    end
  end
end
local function route_message(id, send_state, route)
  for _, message in ipairs(host.messages) do
    if message.id == id then
      message.revision = message.revision + 1
      message["delivery"], message.route = send_state, route
      host.revision = host.revision + 1
      input.receive(state, { revision = host.revision, suspended = false,
        upsert = { vim.deepcopy(message) }, removed = {} })
      return
    end
  end
  error("host message is missing: " .. id)
end
local path_prompt = "/workspace/Screen shot.png\n[Image #1]\n\n"
compose(path_prompt)
require("forge.views.harness.commands").submit()
assert(composer_text() == "" and state.pending_submit[1].text == path_prompt and #state.queue == 0)
local first = host.requests[1]
compose("first follow-up")
require("forge.views.harness.commands").queue_submit()
compose("second follow-up")
require("forge.views.harness.commands").queue_submit()
assert(#state.queue == 0 and #state.pending_submit == 3 and #host.requests == 3,
  "queued drafts must submit independent host commands before earlier acknowledgements")
compose("newer draft")
current = false
host.flush()
assert(composer_text() == "newer draft", "retired capture overwrote the replacement composer")
assert(#state.queue == 3 and #state.pending_submit == 0,
  "host input updates must replace the captured drafts")
-- Replay the applied receipt as a second observation of that revision.
input.receive(state, vim.deepcopy(assert(host.operations[first.spec.params.id])))
assert(#state.queue == 3 and #state.pending_submit == 0 and #host.messages == 3,
  "duplicate receipt removed another message or duplicated host input")
current = true

require("forge.views.harness.turn_control").cancel_turn()
assert(#state.queue == 3, "requesting cancellation must preserve queued input")
local cancellation = client:take(rpc.active.turn_cancel)
assert(cancellation.spec.params.restore_prompt_if_no_output)
cancellation:reply({})
local count = #host.requests
require("forge.views.harness.winbar").render()
assert(#host.requests == count and composer_text() == "newer draft", "pause drained queued input or overwrote typing")
require("forge.views.harness.task_commands").apply({ action = "resume" })
client:take(rpc.active.command_apply):reply({ state = "completed" })

compose("active-turn addition")
dofile("nvim/plugins/forge/tests/support/activity.lua").set_busy(state, false)
state.execution_busy = true
require("forge.views.harness.commands").submit()
---@type { id: string, text: string, delivery?: string }
local addition = assert(state.pending_submit[#state.pending_submit])
assert(addition.text == "active-turn addition" and #state.pending_steer == 0,
  "local busy state must not invent host steering admission")
assert(host.requests[#host.requests].spec.params.action.message.can_steer,
  "stale local busy state bypassed host routing")
host.flush()
assert(assert(retained_message("active-turn addition"))["delivery"] == "queued" and #state.pending_steer == 0,
  "a queued receipt must not imply native steering")
route_message(addition.id, "delivering", "steering")
assert(#state.pending_steer == 1 and state.pending_steer[1].id == addition.id and #state.pending_submit == 0,
  "host routing must move the original message into pending steering")
route_message(addition.id, "accepted", "steering")
assert(not retained_message("active-turn addition") and #state.pending_steer == 0,
  "host acceptance must remove only the accepted steering message")
assert(#state.queue == 3 and composer_text() == "", "steering acceptance changed unrelated queued input")

state.active_check_run = "check"
compose("replace check")
local control_count = #controls
require("forge.views.harness.commands").submit()
assert(#controls == control_count, "Lua interrupted checks instead of submitting input")
assert(host.requests[#host.requests].spec.params.action.message.text == "replace check"
  and host.requests[#host.requests].spec.params.action.message.can_steer)
compose("draft after cancellation")
require("forge.views.harness.turn_control").cancel_turn()
client:take(rpc.active.turn_cancel):reply({})
assert(composer_text() == "draft after cancellation")
host.flush()
assert(retained_message("replace check"), "cancellation discarded pending input")
state.active_check_run = nil

compose("retract before output")
submission.submit_composer(state, { text = "retract before output", attachments = {} })
host.flush()
local retracted = assert(retained_message("retract before output"))
local retraction_requests = #host.requests
host.retract(retracted.id)
host.flush()
-- A returned prompt stays in the queue as the host's unsent entry; the composer is not written.
eq(composer_text(), "")
eq(#host.requests, retraction_requests)
local returned = assert(retained_message("retract before output"), "retraction lost the prompt")
assert(returned.id ~= retracted.id and returned["delivery"] == "failed")
compose("retract while typing")
submission.submit_composer(state, { text = "retract while typing", attachments = {} })
host.flush()
retracted = assert(retained_message("retract while typing"))
compose("preserve this")
local request_count = #host.requests
host.retract(retracted.id)
local unsent = assert(retained_message("retract while typing"), "retraction over newer text lost the prompt")
assert(composer_text() == "preserve this" and unsent.id ~= retracted.id and unsent["delivery"] == "failed")
assert(#host.requests == request_count, "the editor removed an unsent prompt its composer never took")
errors:assert_none()
end

T["provider_destination"] = function()
local session = require('forge.session')
local rpc = require("forge.rpc")
local host = mock_client.new()
dofile("nvim/plugins/forge/tests/support/provider_catalog.lua").install()
local picker = require('forge.views.picker')
local harness = require('forge.views.harness')
local session_picker = require('forge.views.harness.session_picker')
local preview = require('forge.views.harness.session_preview')
local state = session.harness
state.session = { id = 'source', provider = 'fixture_alpha', workspace = 'workspace' }
state.transcript_win = vim.api.nvim_get_current_win()
dofile("nvim/plugins/forge/tests/support/activity.lua").set_busy(state, false)
state.queue, state.pending_steer = {}, {}
local spec, selected, list_failure, empty_list, previewed, notifications
local preview_request_list = {}
require('forge.infra.notifications').error = function(message) notifications = message end
require('forge.infra.notifications').warn = function(message) notifications = message end
preview.open = function() end
preview.close = function() end
preview.render = function(result) previewed = result end
picker.open = function(next_spec) spec = next_spec end
picker.update = function(next_spec) spec = next_spec end
picker.is_open = function() return false end
picker.close = function(notify)
  if notify ~= false and spec and spec.on_close then spec.on_close() end
end
harness.switch_provider = function(provider, destination)
  selected = { provider = provider, destination = destination }
  return true
end
host:handle(rpc.session.exchange_list, function(request)
  assert(request.spec.session_id == 'source')
  request:reply({ { id = '1' } })
end)
local function reply_preview(request)
  assert(request.spec.session_id == nil, 'preview should only identify the saved timeline in params')
  request:reply({ preview = request.spec.params.session_id })
end
local function respond_to_previews()
  host:handle(rpc.session.preview, function(request)
    preview_request_list[#preview_request_list + 1] = request.spec
    reply_preview(request)
  end)
end
respond_to_previews()
host:handle(rpc.session.list, function(request)
  assert(request.spec.params.scope == 'worktree')
  if list_failure then request:fail('list failed') return end
  request:reply(empty_list and {} or {
    { id = 'chosen', provider = 'fixture_beta', workspace = 'workspace', name = 'Chosen', created_at_ms = 1 },
    { id = 'fixture_alpha', provider = 'fixture_alpha', workspace = 'workspace', name = 'Fixture Alpha', created_at_ms = 2 },
    { id = 'other-workspace', provider = 'fixture_beta', workspace = 'elsewhere', name = 'Other', created_at_ms = 3 },
  })
end)
local function choose_provider()
  require("forge.views.harness.session_actions").select_provider()
  for _, option in ipairs(spec.page_list[1].option_list) do
    if option.value == 'fixture_beta' then spec.on_confirm({ option = option }) return end
  end
  error('missing Fixture Beta provider')
end
local function choose_destination(kind)
  for _, option in ipairs(spec.page_list[1].option_list) do
    if option.value == kind then spec.on_confirm({ option = option }) return end
  end
  error('missing destination')
end
require("forge.views.harness.session_actions").select_provider()
for _, option in ipairs(spec.page_list[1].option_list) do
  if option.value == 'fixture_alpha' then spec.on_confirm({ option = option }) break end
end
assert(spec.page_list[1].title == 'Select Harness' and selected == nil)
choose_provider()
assert(spec.page_list[1].title == 'Select Chat' and selected == nil)
choose_destination('resume')
assert(spec.title == 'Select Session' and spec.page_navigation == 'tabs')
assert(#spec.page_list[1].option_list == 1)
local option = spec.page_list[1].option_list[1]
assert(option.id == 'chosen')
local source_session = state.session
state.session = { id = 'later-view', provider = 'fixture_alpha', workspace = 'workspace' }
spec.on_change({ page = spec.page_list[1], option = option, preview_height = 7 })
state.session = source_session
assert(previewed.preview == 'chosen')
assert(preview_request_list[#preview_request_list].params.session_id == 'chosen',
  'the cross-provider candidate belongs in preview params')
local winbar_rows = state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win)
  and vim.wo[state.transcript_win].winbar ~= '' and 1 or 0
eq(preview_request_list[#preview_request_list].params.viewport_rows, 6 - winbar_rows)
assert(selected == nil and state.session.id == 'source', 'preview must not switch sessions')
host:defer(rpc.session.preview)
spec.on_change({ page = spec.page_list[1], option = option })
local cleared_preview = host:take(rpc.session.preview)
spec.on_change({ page = spec.page_list[1], option = nil })
previewed = nil
reply_preview(cleared_preview)
assert(previewed == nil, 'clearing selection must invalidate an outstanding preview')
spec.on_change({ page = spec.page_list[1], option = option })
local closed_preview = host:take(rpc.session.preview)
respond_to_previews()
spec.on_confirm({ option = option })
selected.destination.on_settled()
reply_preview(closed_preview)
assert(previewed == nil, 'a closed destination picker must reject late preview callbacks')
assert(selected.provider == 'fixture_beta' and selected.destination.session_id == 'chosen')
assert(selected.destination.open_mode == 'current')
assert(state.session.id == 'source', 'selection changed the source before startup')
selected = nil
choose_provider()
choose_destination('resume')
local select_tab = assert(vim.iter(spec.page_list[1].action_list):find(function(action)
  return action.command == 'select_tab'
end))
select_tab.callback({ option = spec.page_list[1].option_list[1] })
assert(selected.provider == 'fixture_beta' and selected.destination.session_id == 'chosen')
assert(selected.destination.open_mode == 'tab')
selected = nil
choose_provider()
empty_list = true
choose_destination('resume')
assert(#spec.page_list[1].option_list == 0)
spec.on_close()
wait_until(function() return spec.page_list[1].title == 'Select Chat' end, 'closing an empty session list did not return to destinations')
assert(selected == nil and spec.page_list[1].title == 'Select Chat')
choose_destination('new')
assert(selected.destination.kind == 'new')
selected = nil
choose_provider()
list_failure = true
choose_destination('resume')
wait_until(function() return spec.page_list[1].title == 'Select Chat' end, 'a failed session list did not return to destinations')
assert(notifications == 'list failed' and selected == nil)
assert(session_picker._state_for_test() == nil)
list_failure, empty_list = false, false
state.session = nil
session_picker.open({ transcript_win = state.transcript_win })
local preview_request_count = #preview_request_list
previewed, notifications = nil, nil
for _, candidate in ipairs(spec.page_list[1].option_list) do
  spec.on_change({ page = spec.page_list[1], option = candidate })
  assert(previewed and previewed.preview == candidate.id, 'hover must preview saved history without a caller')
end
assert(#preview_request_list == preview_request_count + #spec.page_list[1].option_list)
assert(notifications == nil and state.session == nil, 'preview must not warn or initialize a caller')
session_picker.close()
state.session = source_session
state.pending_steer = { { prompt = 'pending' } }
assert(harness.provider_switch_refusal() ~= nil)
end
local function session_tabs(transcript_blocks)
  require("forge.infra.config").setup({})
  require("forge.infra.highlights").setup()

  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local navigation = require("forge.views.harness.session_navigation")
  local picker = require("forge.views.picker")
  local session = require("forge.session")

  local workspace_path = vim.fn.getcwd()
  local deleted_by_id = {}
  local document_request_by_session = {}
  local open_document_by_session = {}
  local stop = { requests = {}, fail_next = false }
  local failures = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })

  ---@param session_id string
  ---@return table
  local function session_record(session_id)
    return { id = session_id, name = session_id .. " name", provider = "mock", model = "mock",
      approval_mode = "ask", workspace = workspace_path, created_at_ms = 1 }
  end

  local function session_snapshot(session_id)
    return { session = session_record(session_id), runtime_epoch = session_id .. "-owner" }
  end

  ---Build a native document response for the production presentation adapter.
  local function document_snapshot(document, text)
    return { document = document, revision = 0, block = { { id = "body", text = { text },
      metadata = { target = {}, decoration = {}, editable_region = {} } } } }
  end

  local function attached(request, result)
    local requested = assert(request.spec.params.attachment)
    local id = result.session.id
    local transcript = document_snapshot(requested.document_id, id .. " transcript")
    if transcript_blocks then transcript.block = vim.deepcopy(transcript_blocks) end
    open_document_by_session[id] = requested.document_id
    return mock_client.attachment(request.spec.params, result, transcript, document_snapshot(requested.document_id .. ":status", "Waiting"))
  end

  local listed_id_list = {}
  -- Session tabs exercise the editor's scheduled requests across tab changes.
  local function reply(request, result)
    vim.schedule(function() request:reply(result) end)
  end
  host:handle(rpc.active.input_get, function(request)
    reply(request, { revision = 0, messages = {}, suspended = true, execution_busy = false })
  end)
  host:handle(rpc.active.provider_model_list, function(request) reply(request, {}) end)
  host:handle(rpc.session.list, function(request)
    local result = {}
    for _, session_id in ipairs(listed_id_list) do
      if not deleted_by_id[session_id] then
        local entry = session_record(session_id)
        local view = navigation._registry_for_test()[session_id]
        entry.active = view ~= nil and view.host_error == nil
        result[#result + 1] = entry
      end
    end
    reply(request, result)
  end)
  host:handle(rpc.session.preview, function(request)
    reply(request, { document = "session-preview", revision = 0, block = {
      { id = "preview", text = { "preview " .. request.spec.params.session_id },
        metadata = { decoration = {}, target = {}, editable_region = {} } },
    } })
  end)
  host:handle(rpc.session.delete, function(request)
    local session_id = request.spec.params.session_id
    deleted_by_id[session_id] = true
    reply(request, { deleted = session_id })
  end)
  host:handle(rpc.session.resume, function(request)
    reply(request, attached(request, session_snapshot(request.spec.params.session_id)))
  end)
  host:handle(rpc.active.state_get, function(request)
    reply(request, session_snapshot(request.spec.session_id))
  end)
  host:handle(rpc.active.stop, function(request)
    stop.requests[#stop.requests + 1] = request.spec
    if stop.fail_next then
      stop.fail_next = false
      request:fail("mock stop failure", { code = "shutdown_failed" })
    else
      local session_id = request.spec.session_id
      open_document_by_session[session_id] = nil
      reply(request, { stopped = session_id, runtime_epoch = session_snapshot(session_id).runtime_epoch })
    end
  end)
  host:handle(rpc.text_initialize, function(request)
    reply(request, { profile = request.spec.params.profile, profile_revision = 1 })
  end)
  host:handle(rpc.active.document, function(request)
    local session_id, params = request.spec.session_id, request.spec.params
    if params.operation ~= "close" then
      document_request_by_session[session_id] = (document_request_by_session[session_id] or 0) + 1
    end
    if deleted_by_id[session_id] then
      -- The host reports a deleted session's documents with its generic request failure code.
      vim.schedule(function() request:fail("session not found", { code = "request_failed" }) end)
    elseif params.operation == "open" then
      if open_document_by_session[session_id] and open_document_by_session[session_id] ~= params.document then
        vim.schedule(function() request:fail("session presentation is already owned by another document lifetime",
          { code = "request_failed" }) end)
        return
      end
      open_document_by_session[session_id] = params.document
      local transcript = document_snapshot(params.document, session_id .. " transcript")
      if transcript_blocks then transcript.block = vim.deepcopy(transcript_blocks) end
      reply(request, { transcript = transcript,
        status = document_snapshot(params.document .. ":status", "Waiting") })
    elseif params.operation == "background_terminals" then
      reply(request, { supported = false })
    elseif params.operation == "sync" then
      reply(request, { patch = {}, status = document_snapshot(params.document .. ":status", "Waiting") })
    elseif params.operation == "close" then
      if open_document_by_session[session_id] == params.document then open_document_by_session[session_id] = nil end
      reply(request, { closed = true })
    elseif params.operation == "input" and vim.startswith(params.input.target, "fork-source:") then
      reply(request, { kind = "session", session_id = params.input.target:sub(#"fork-source:" + 1) })
    else
      reply(request, { patch = {} })
    end
  end)

  ---@param state ForgeHarnessViewState
  local function settled(state)
    wait_until(function() return state.transcript_view and state.transcript_view.ready end,
      "presentation did not become ready", { timeout_ms = 2000 })
  end

  ---Construct a session in its own tab with a real presentation.
  ---@param session_id string
  ---@return ForgeHarnessViewState
  local function create_session(session_id)
    local pending = navigation.begin_new(session_id)
    local state = pending.state

    navigation.complete_pending(pending, session_snapshot(session_id))
    settled(state)
    listed_id_list[#listed_id_list + 1] = session_id
    return state
  end

  ---Open /sessions from `state`, filter to `session_id`, and run the `key` action.
  ---@param state ForgeHarnessViewState
  ---@param session_id string
  ---@param key string
  ---@param mode? "n"|"i"
  local function picker_action(state, session_id, key, mode)
    vim.api.nvim_set_current_win(state.composer_win)
    require("forge.views.harness.session_actions").open_session_picker()
    wait_until(function() return picker.is_open("sessions") end, "session picker did not open")
    keymap.invoke("/")
    local active_picker = picker._state_for_test()
    buffer.set(active_picker.search_buf, { session_id })
    vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active_picker.search_buf })
    keymap.invoke(key, { mode = mode or "i", window = mode == "n" and active_picker.win or active_picker.search_win })
  end
  return {
    create = create_session, action = picker_action, registry = navigation._registry_for_test(),
    deleted = deleted_by_id, requests = document_request_by_session, failures = failures,
    stop = stop, snapshot = session_snapshot, attached = attached,
    session = session, picker = picker, host = host,
  }
end

T["provider_switch_adopts_the_opening_attachment_without_waiting_for_execution"] = function()
  local tabs, rpc = session_tabs(), require("forge.rpc")
  local source = tabs.create("orchard")
  stub(require("forge.client"), "provider_map", function() return { codex = { label = "Codex", selectable = true } } end)
  tabs.host:defer(rpc.session.new)
  tabs.host:defer(rpc.settings_provider_set)
  assert(require("forge.views.harness").switch_provider("codex", { kind = "new" }))
  local opening = tabs.host:take(rpc.session.new)
  local requested = assert(opening.spec.params.attachment)
  local result = tabs.snapshot("meadow")
  result.session.provider = "codex"
  result.attachment = { request_id = requested.request_id, execution_ready = false,
    input = { revision = 0, messages = {}, suspended = false }, document = {
      transcript = { document = requested.document_id, revision = 0, block = {} },
      status = { document = requested.document_id .. ":status", revision = 0, block = {} },
    } }
  opening:reply(result)
  wait_until(function() return tabs.registry.meadow and tabs.registry.meadow.timeline_tab end,
    "provider switch waited for execution readiness")
  local target = tabs.registry.meadow
  eq(target.provider_ready, false)
  eq(target.transcript_view.document, requested.document_id)
  eq(source.switching_provider, false)
  tabs.host:expect_no_request(rpc.settings_provider_set)
  tabs.host:publish("session_readiness", { runtime_epoch = result.runtime_epoch,
    request_id = requested.request_id, execution_ready = true }, result.session.id)
  local preference = tabs.host:take(rpc.settings_provider_set)
  eq(preference.spec.params.provider, "codex")
  preference:reply({})
  eq(require("forge.infra.config").options.harness.provider, "codex")
  tabs.failures:assert_none()
end

T["provider_switch_to_a_saved_session_waits_for_execution_before_saving_the_default"] = function()
  local tabs, rpc = session_tabs(), require("forge.rpc")
  tabs.create("orchard")
  stub(require("forge.client"), "provider_map", function() return { codex = { label = "Codex", selectable = true } } end)
  tabs.host:defer(rpc.session.resume)
  tabs.host:defer(rpc.settings_provider_set)
  assert(require("forge.views.harness").switch_provider("codex", { kind = "resume", session_id = "meadow" }))
  local opening = tabs.host:take(rpc.session.resume)
  local result = tabs.attached(opening, tabs.snapshot("meadow"))
  result.session.provider = "codex"
  result.attachment.execution_ready = false
  opening:reply(result)
  wait_until(function() return tabs.registry.meadow and tabs.registry.meadow.timeline_tab end,
    "provider switch waited for execution readiness")
  tabs.host:expect_no_request(rpc.settings_provider_set)
  tabs.host:publish("session_readiness", { runtime_epoch = result.runtime_epoch,
    request_id = result.attachment.request_id, execution_ready = true }, result.session.id)
  local preference = tabs.host:take(rpc.settings_provider_set)
  eq(preference.spec.params.provider, "codex")
  preference:reply({})
  eq(require("forge.infra.config").options.harness.provider, "codex")
  tabs.failures:assert_none()
end

T["editor_prompt_uses_attached_input_in_background_and_closes_the_unused_document"] = function()
  local tabs, rpc = session_tabs(), require("forge.rpc")
  local path = temp.file(".lua", { "local crop = 'pear'" })
  vim.cmd.edit(vim.fn.fnameescape(path))
  local window = vim.api.nvim_get_current_win()
  local tab_count = #vim.api.nvim_list_tabpages()
  tabs.host:defer(rpc.session.new)
  tabs.host:defer(rpc.active.input_apply)
  require("forge.views.harness.editor_prompt").open("ask", { args = "Which crop?", range = 0, line1 = 1, line2 = 1 })
  local opening = tabs.host:take(rpc.session.new)
  local requested = assert(opening.spec.params.attachment)
  local result = tabs.snapshot("meadow")
  result.attachment = { request_id = requested.request_id, execution_ready = false,
    input = { revision = 0, messages = {}, suspended = false }, document = {
      transcript = { document = requested.document_id, revision = 0, block = {} },
      status = { document = requested.document_id .. ":status", revision = 0, block = {} },
    } }
  opening:reply(result)
  local sent = tabs.host:take(rpc.active.input_apply)
  eq(sent.spec.session_id, "meadow")
  assert(sent.spec.params.action.message.text:find("Which crop?", 1, true))
  eq(vim.api.nvim_get_current_win(), window)
  eq(#vim.api.nvim_list_tabpages(), tab_count)
  assert(vim.iter(tabs.host.requests):any(function(request)
    return request.spec.method == rpc.method_name(rpc.active.document) and request.spec.params.operation == "close"
      and request.spec.params.document == requested.document_id
  end), "background prompt left an unused document open")
  tabs.host:expect_no_request(rpc.active.input_get)
  tabs.host:expect_no_request(rpc.active.state_get)
  sent:reply({ revision = 1 })
  tabs.failures:assert_none()
end

local function profile_editor_opening()
  local tabs, rpc = session_tabs(), require("forge.rpc")
  local path = temp.file(".lua", { "local crop = 'pear'" })
  vim.cmd.edit(vim.fn.fnameescape(path))
  tabs.host:defer(rpc.session.new)
  tabs.host:defer(rpc.active.configure)
  tabs.host:defer(rpc.active.input_apply)
  require("forge.views.harness.editor_prompt").open("ask", { args = "", range = 0, line1 = 1, line2 = 1 })
  local prompt = require("forge.shared.prompt")
  local editor = assert(prompt.get(vim.api.nvim_get_current_buf()))
  prompt.configure(editor, { service_tier = "fast" })
  buffer.set(editor.buffer, { "Which crop?" })
  keymap.feed("<C-s>")
  local opening = tabs.host:take(rpc.session.new)
  local result = tabs.attached(opening, tabs.snapshot("meadow"))
  result.attachment.execution_ready = false
  opening:reply(result)
  return tabs, rpc, editor, result
end

T["editor_prompt_applies_extra_settings_only_after_execution_is_ready"] = function()
  local tabs, rpc, _, result = profile_editor_opening()
  tabs.host:expect_no_request(rpc.active.configure)
  tabs.host:expect_no_request(rpc.active.input_apply)
  tabs.host:publish("session_readiness", { runtime_epoch = result.runtime_epoch,
    request_id = result.attachment.request_id, execution_ready = true }, result.session.id)
  local configuration = tabs.host:take(rpc.active.configure)
  eq(configuration.spec.params.service_tier, "fast")
  configuration:reply({})
  local sent = tabs.host:take(rpc.active.input_apply)
  eq(sent.spec.session_id, "meadow")
  sent:reply({ revision = 1 })
  tabs.failures:assert_none()
end

T["editor_prompt_keeps_the_draft_when_execution_initialization_fails"] = function()
  local tabs, rpc, editor, result = profile_editor_opening()
  tabs.host:publish("session_readiness", { runtime_epoch = result.runtime_epoch,
    request_id = result.attachment.request_id, execution_ready = false, error = "Provider unavailable" }, result.session.id)
  tabs.host:expect_no_request(rpc.active.configure)
  tabs.host:expect_no_request(rpc.active.input_apply)
  eq(buffer.text(editor.buffer), "Which crop?")
  assert(vim.api.nvim_win_is_valid(editor.target.window))
end

T["worktree submits the original session through current branch setup without a picker"] = function()
  local tabs, rpc = session_tabs(), require("forge.rpc")
  local state = tabs.create("orchard")
  tabs.host:respond(rpc.active.prompt_history_record, {})
  local terminal = require("forge.views.status.worktree_terminal")
  local base = { reference = "refs/heads/pear", commit = "abc" }
  local checkout = { path = vim.fn.tempname(), branch = "team/pear-harvest", commit = "abc" }
  local handed
  stub(terminal, "check", function() end)
  stub(terminal, "preflight", function(done) done() end)
  stub(terminal, "open", function(_, _, _, _, _, handoff) handed = handoff end)
  stub(require("forge.integrations.utility_settings"), "load_config", function(_, done) done({ model = "small" }) end)
  tabs.host:handle(rpc.repository_generation, function(request)
    eq(request.spec.params.prompt, "Count pears\nby season")
    request:reply({ message = "pear-harvest" })
  end)
  tabs.host:handle(rpc.repository_status_context, function(request)
    local params = request.spec.params
    if params.operation == "worktree_branches" then
      request:reply({ root = vim.fn.tempname(), source = state.session.workspace, bases = { base },
        worktree = { branch_prefix = "team/", copy_paths = { "notes" } },
        checkouts = { { path = state.session.workspace, branch = "pear", commit = "abc" } } })
    elseif params.operation == "worktree_create" then
      eq({ params.base, params.branch }, { base, checkout.branch })
      request:reply(checkout)
    else
      eq(params.operation, "worktree_copy")
      request:reply(checkout)
    end
  end)
  buffer.set(state.composer_buf, { "/worktree Count pears", "by season" })
  require("forge.views.harness.commands").submit()
  wait_until(function() return handed ~= nil end, "Missing handoff: " .. vim.inspect(tabs.failures))
  eq({ handed.session_id, handed.workspace, handed.prompt.text }, { "orchard", checkout.path, "Count pears\nby season" })
  eq(#tabs.stop.requests, 1)
  eq(state.timeline_tab, nil)
end

T["an incoming worktree action opens a fresh tab and leaves the current draft intact"] = function()
  local tabs, rpc = session_tabs(), require("forge.rpc")
  local original = tabs.create("orchard")
  buffer.set(original.composer_buf, { "Keep these notes" })
  tabs.host:handle(rpc.session.new, function(request) request:reply(tabs.attached(request, tabs.snapshot("harvest"))) end)
  stub(vim.env, "WEZTERM_PANE", "17")
  local receipt = temp.directory("harvest") .. "/receipt"
  vim.fn.writefile({}, receipt)
  vim.fn.writefile({ vim.json.encode({ workspace = vim.fn.getcwd(), initial_prompt = "Count apples" }) }, receipt .. ".prompt")
  local delivered
  stub(require("forge.views.harness.open_view"), "submit_initial_prompt", function(state, prompt, done)
    delivered = { state.session.id, prompt }
    done()
    return true
  end)
  require("forge.views.harness.worktree").receive(receipt)
  wait_until(function() return delivered ~= nil end, "Issue prompt was not delivered", { errors = tabs.failures })
  eq(delivered, { "harvest", "Count apples" })
  eq(vim.api.nvim_get_current_tabpage() ~= original.timeline_tab, true)
  eq(vim.api.nvim_buf_get_lines(original.composer_buf, 0, -1, false), { "Keep these notes" })
  eq(vim.fn.readfile(receipt), { "17 " .. vim.fn.getpid() })
end

T["worktree destination acknowledges literal prompt only after input admission"] = function()
  local state, mock = harness_view.open()
  buffer.set(state.composer_buf, { "" })
  state.session.workspace = vim.fn.getcwd()
  local id = state.session.id
  stub(require("forge.session").harness_by_id, id, state)
  stub(vim.env, "WEZTERM_PANE", "17")
  stub(require("forge.views.harness"), "open", function(target, live, activation)
    eq({ target, live }, { id, true })
    activation.on_ready()
  end)
  local receipt = temp.directory("orchard") .. "/receipt"
  vim.fn.writefile({}, receipt)
  local prompt = "/new fruit\nCount 'pears' | apples"
  vim.fn.writefile({ vim.json.encode({ session_id = id, workspace = state.session.workspace,
    prompt = { text = prompt, attachments = {} } }) }, receipt .. ".prompt")
  require("forge.views.harness.worktree").receive(receipt)
  eq(mock.submitted.action.message.text, prompt)
  eq(vim.fn.filereadable(receipt .. ".prompt"), 0)
  eq(vim.fn.readfile(receipt), {})
  mock.submission:reply({ operation_id = mock.submitted.id, revision = state.input.revision + 1,
    suspended = false, upsert = {}, removed = {} })
  eq(vim.fn.readfile(receipt), { "17 " .. vim.fn.getpid() })
end

T["enter on a saved fork notice opens the source session"] = function()
  local tabs = session_tabs()
  local parent = tabs.create("orchard")
  local rpc = require("forge.rpc")
  local row = "──── Forked from Orchard · 1 minute ago ────"
  tabs.host:handle(rpc.session.resume, function(request)
    request:fail("busy", { code = "session_lease_conflict", data = { session_id = "harvest" } })
  end)
  tabs.host:handle(rpc.session.transcript_get, function(request)
    request:reply(saved_transcript_reply(request, tabs.snapshot("harvest").session, {
      { id = "fork-notice:harvest", text = { row }, metadata = { target = {
        { id = "fork-source:orchard", range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #row } } },
      } } },
    }))
  end)
  require("forge.views.harness.session_navigation").resume("harvest")
  wait_until(function() return vim.api.nvim_get_current_line() == row end, "saved fork did not render")
  local window = vim.api.nvim_get_current_win()
  for _, column in ipairs({ 0, assert(row:find("Orchard", 1, true)) - 1, #row - #"─" }) do
    vim.api.nvim_set_current_win(window)
    vim.api.nvim_win_set_cursor(window, { 1, column })
    keymap.invoke("<CR>")
    wait_until(function() return vim.api.nvim_get_current_tabpage() == parent.timeline_tab end, "source session did not open")
    keymap.invoke(",")
    eq(vim.api.nvim_get_current_win(), window)
    eq(vim.api.nvim_win_get_cursor(window), { 1, column })
  end
end

T["an unavailable parent leaves the child timeline open"] = function()
  local tabs = session_tabs()
  local child = tabs.create("harvest")
  vim.api.nvim_set_current_win(child.transcript_win)
  tabs.host:handle(require("forge.rpc").session.resume, function(request)
    request:fail("session not found", { code = "request_failed" })
  end)
  require("forge.views.harness.session_navigation").open_parent("orchard")
  wait_until(function() return #tabs.failures > 0 end, "missing parent error")
  eq(tabs.failures:messages(), { "session not found" })
  eq(vim.api.nvim_get_current_win(), child.transcript_win)
end

T["session filters reach other repositories without changing the resume destination"] = function()
  local tabs, rpc = session_tabs(), require("forge.rpc")
  local current = tabs.create("current")
  local workspace = current.session.workspace
  local root = vim.fs.root
  stub(vim.fs, "root", function(source, marker)
    if source == workspace and marker == ".git" then return workspace end
    return root(source, marker)
  end)
  local remote = tabs.snapshot("orchard").session
  remote.workspace = vim.fn.tempname()
  tabs.host:handle(rpc.session.list, function(request)
    request:reply(request.spec.params.scope == "all" and { remote } or { current.session })
  end)
  require("forge.views.harness.session_actions").open_session_picker()
  local function rows() return buffer.text(tabs.picker._state_for_test().buf) end
  eq(rows():find("orchard", 1, true), nil)
  keymap.invoke("<Tab>")
  eq(rows():find("orchard", 1, true), nil)
  keymap.invoke("<C-o>")
  assert(rows():find("orchard", 1, true))
  keymap.invoke("<CR>")
  wait_until(function() return tabs.session.harness.session.id == "orchard" end, "saved session did not resume")
  eq(tabs.session.harness.session.workspace, workspace)
end

T["non-Git session filters skip Repo and keep a live session in its workspace"] = function()
  local tabs, rpc = session_tabs(), require("forge.rpc")
  local current = tabs.create("current")
  local workspace = current.session.workspace
  local root = vim.fs.root
  stub(vim.fs, "root", function(source, marker)
    if source == workspace and marker == ".git" then return nil end
    return root(source, marker)
  end)
  local remote = tabs.snapshot("orchard").session
  remote.workspace, remote.active = vim.fn.tempname(), true
  tabs.host:handle(rpc.session.list, function(request)
    request:reply(request.spec.params.scope == "all" and { remote } or { current.session })
  end)
  require("forge.views.harness.session_actions").open_session_picker()
  keymap.invoke("<Tab>")
  assert(buffer.text(tabs.picker._state_for_test().buf):find("orchard", 1, true))
  keymap.invoke("<CR>")
  tabs.host:expect_no_request(rpc.session.resume)
  eq(tabs.session.harness.session.id, "current")
  assert(tabs.picker.is_open("sessions"))
end

T["discussion jumps focus the exact prompt and its working heading on resume and reuse"] = function()
  local function block(id, text)
    return { id = id, text = { text }, metadata = { target = {}, decoration = {}, editable_region = {},
      transcript_exchange = id:match("^%d+") } }
  end
  local tabs = session_tabs({
    block("10:prompt", "Same question"), block("10:summary", "Thought 2s"),
    block("11:prompt", "Same question"), block("11:summary", "Working 2s"), block("11:tool", "Running"),
  })
  local source = vim.api.nvim_get_current_win()
  local rpc = require("forge.rpc")
  local card = {}
  require("forge.shared.inline_thread").present(card, {
    { session_id = "thread", exchange_id = "10", prompt = "Same question", prompt_stream_id = "a" },
    { session_id = "thread", exchange_id = "11", prompt = "Same question", prompt_stream_id = "b", active_state = "running" },
  })
  local selected
  stub(require("forge.views.review.draft_comments"), "message_at_cursor", function() return selected end)
  local function jump(message, row)
    vim.api.nvim_set_current_win(source)
    selected = assert(message)
    eq(require("forge.shared.inline_thread").jump(source), true)
    wait_until(function()
      local state = tabs.session.harness_by_id.thread
      return state and vim.api.nvim_get_current_win() == state.transcript_win
        and vim.api.nvim_win_get_cursor(state.transcript_win)[1] == row
    end, "thread navigation did not focus the transcript")
    tabs.failures:assert_none()
    eq(vim.api.nvim_win_get_cursor(0)[1], row)
  end
  jump(card.replies[1].message, 3)
  jump(card.replies[2].message, 4)
  jump(card.message, 1)
  local state = tabs.session.harness_by_id.thread
  state.transcript_view.timeline_key = "worker-1"
  state.selected_agent_run_id = "worker-1"
  jump(card.replies[2].message, 4)
  eq(state.selected_agent_run_id, nil)
  eq(state.transcript_view.timeline_key, "main")
  tabs.host:expect_no_request(rpc.session.transcript_get)
end

T["a streaming answer opens its live row without reading saved history"] = function()
  local tabs = session_tabs({
    { id = "12:prompt", text = { "Weather?" }, metadata = { transcript_exchange = "12" } },
    { id = "rain:content:rain:message:1", text = { "Cloudy" }, metadata = { transcript_exchange = "12" } },
    { id = "12:tool", text = { "Forecast" }, metadata = { transcript_exchange = "12" } },
  })
  local source = vim.api.nvim_get_current_win()
  local message = { session_id = "weather", exchange_id = "12", stream_id = "message:rain:message:1" }
  stub(require("forge.views.review.draft_comments"), "message_at_cursor", function() return message end)
  eq(require("forge.shared.inline_thread").jump(source), true)
  wait_until(function()
    return vim.api.nvim_get_current_line() == "Cloudy"
  end, "streaming answer did not open")
  tabs.host:expect_no_request(require("forge.rpc").session.transcript_get)
  eq(require("forge.infra.jump").back(vim.api.nvim_get_current_win()), true)
  eq(vim.api.nvim_get_current_win(), source)
  tabs.failures:assert_none()
end

T["a missing answer still opens the session and allows a second jump"] = function()
  local tabs = session_tabs()
  local source = vim.api.nvim_get_current_win()
  stub(require("forge.views.review.draft_comments"), "message_at_cursor", function()
    return { session_id = "garden", exchange_id = "8", stream_id = "message:seed:message:1" }
  end)
  for _ = 1, 2 do
    eq(require("forge.shared.inline_thread").jump(source), true)
    wait_until(function()
      local state = tabs.registry.garden
      return state and vim.api.nvim_get_current_win() == state.transcript_win
    end, "discussion did not open")
    eq(require("forge.infra.jump").back(vim.api.nvim_get_current_win()), true)
  end
  tabs.failures:assert_none()
end

T["discussion navigation reuses a read-only tab until this editor takes control"] = function()
  local answer = { id = "tide:content:tide:message:1", text = { "Low water" }, metadata = { transcript_exchange = "42" } }
  local tabs, rpc = session_tabs({ answer }), require("forge.rpc")
  local source = vim.api.nvim_get_current_win()
  stub(require("forge.views.review.draft_comments"), "message_at_cursor", function()
    return { session_id = "lake", exchange_id = "42", stream_id = "message:tide:message:1" }
  end)
  local held, documents = true, {}
  tabs.host:handle(rpc.session.resume, function(request)
    if held then request:fail("busy", { code = "session_lease_conflict", data = { session_id = "lake" } })
    else request:reply(tabs.attached(request, tabs.snapshot("lake"))) end
  end)
  tabs.host:handle(rpc.session.transcript_get, function(request)
    documents[#documents + 1] = request.spec.params.attachment.document_id
    request:reply(saved_transcript_reply(request, tabs.snapshot("lake").session,
      { mock_client.recording("expanded-prompt.json"), answer }))
  end)
  local destination
  for _ = 1, 2 do
    eq(require("forge.shared.inline_thread").jump(source), true)
    wait_until(function() return vim.api.nvim_get_current_line() == "Low water" end, "saved answer did not open")
    destination = destination or vim.api.nvim_get_current_win()
    eq(vim.api.nvim_get_current_win(), destination)
    -- A reused tab shows its answer before the refresh links this jump.
    wait_until(function() return require("forge.infra.jump").back(destination) end, "the jump had no way back")
  end
  eq(documents[2], documents[1])

  held = false
  local tab = vim.api.nvim_win_get_tabpage(destination)
  eq(require("forge.shared.inline_thread").jump(source), true)
  wait_until(function()
    local state = tabs.registry.lake
    return state and state.transcript_win == vim.api.nvim_get_current_win()
      and vim.api.nvim_get_current_line() == "Low water"
  end, "live answer did not replace the saved transcript")
  local state = tabs.registry.lake
  eq(state.timeline_tab, tab)
  eq(vim.api.nvim_win_is_valid(destination), false)
  eq(vim.api.nvim_win_get_buf(state.composer_win), state.composer_buf)
  assert(vim.iter(tabs.host.requests):any(function(request)
    return request.spec.session_id == "lake" and request.spec.params.operation == "close"
      and request.spec.params.document == documents[1]
  end), "the host still holds the replaced saved document")
  tabs.failures:assert_none()
end

T["a superseded discussion releases its provisional transcript"] = function()
  local tabs, rpc = session_tabs(), require("forge.rpc")
  local source = vim.api.nvim_get_current_win()
  local message = { session_id = "forest", exchange_id = "7", stream_id = "message:tree:message:1" }
  stub(require("forge.views.review.draft_comments"), "message_at_cursor", function() return message end)
  tabs.host:defer(rpc.session.resume)
  local discussion = require("forge.shared.inline_thread")
  discussion.jump(source)
  local older = tabs.host:take(rpc.session.resume)
  message = { session_id = "river", exchange_id = "8", stream_id = "message:fish:message:1" }
  discussion.jump(source)
  local newer = tabs.host:take(rpc.session.resume)
  older:reply(tabs.attached(older, tabs.snapshot("forest")))
  newer:reply(tabs.attached(newer, tabs.snapshot("river")))
  wait_until(function() return tabs.registry.river and tabs.registry.river.transcript_view.ready end, "missing session")
  eq(tabs.registry.forest, nil)
  assert(vim.iter(tabs.host.requests):any(function(request)
    return request.spec.method == rpc.method_name(rpc.active.document) and request.spec.session_id == "forest"
      and request.spec.params.operation == "close"
      and request.spec.params.document == older.spec.params.attachment.document_id
  end), "superseded discussion stayed attached")
end

local function submit_last(tabs)
  tabs.host:respond(require("forge.rpc").active.prompt_history_record, {})
  buffer.set(tabs.session.harness.composer_buf, { "/last" })
  require("forge.views.harness.commands").submit()
end

T["last toggles the two most recently focused sessions without reopening their tabs"] = function()
  local tabs = session_tabs()
  local first = tabs.create("first")
  local other = tabs.create("other")
  local foo = tabs.create("foo")
  vim.api.nvim_set_current_win(first.transcript_win)
  vim.api.nvim_set_current_win(first.composer_win)
  require("forge.views.harness.winbar").refresh(other)
  buffer.set(foo.composer_buf, { "unsent" })
  submit_last(tabs)
  eq(vim.api.nvim_get_current_win(), foo.composer_win)
  eq(buffer.text(foo.composer_buf), "unsent")
  submit_last(tabs)
  eq(vim.api.nvim_get_current_win(), first.composer_win)
  eq(buffer.text(first.composer_buf), "")
  tabs.host:expect_no_request(require("forge.rpc").session.resume)
  tabs.failures:assert_none()
end

T["last session shortcut preserves drafts and links the destination transcript back"] = function()
  local tabs = session_tabs()
  local first = tabs.create("first")
  local foo = tabs.create("foo")
  buffer.set(foo.composer_buf, { "work in progress" })
  keymap.invoke("<leader>l")
  eq(vim.api.nvim_get_current_win(), first.composer_win)
  vim.api.nvim_set_current_win(first.transcript_win)
  keymap.invoke(",")
  eq(vim.api.nvim_get_current_win(), foo.composer_win)
  eq(buffer.text(foo.composer_buf), "work in progress")
  vim.api.nvim_set_current_win(foo.transcript_win)
  keymap.invoke("<leader>l")
  eq(vim.api.nvim_get_current_win(), first.composer_win)
  tabs.failures:assert_none()
end

T["last restores a saved visit in the startup tab and toggles back"] = function()
  local visits = require("forge.views.harness.session_visits")
  local workspace = vim.fn.getcwd()
  visits.record({ id = "older", workspace = workspace })
  visits.record({ id = "visited", workspace = workspace })
  package.loaded["forge.views.harness.session_visits"] = nil
  local tabs = session_tabs()
  local startup = tabs.create("startup")
  local tab = startup.timeline_tab
  local rpc = require("forge.rpc")
  tabs.host:respond(rpc.session.list, {
    tabs.snapshot("older").session, tabs.snapshot("startup").session, tabs.snapshot("visited").session,
  })
  submit_last(tabs)
  wait_until(function() return tabs.session.selected_harness().session.id == "visited" end,
    "the saved visit did not replace the startup session", { errors = tabs.failures })
  eq(vim.api.nvim_get_current_tabpage(), tab)
  submit_last(tabs)
  wait_until(function() return tabs.session.selected_harness() == startup end,
    "the startup session did not reopen", { errors = tabs.failures })
  eq(vim.api.nvim_get_current_win(), startup.composer_win)
  tabs.failures:assert_none()
end

T["last ignores a late catalog reply after another tab takes focus"] = function()
  local tabs = session_tabs()
  local rpc = require("forge.rpc")
  local first = tabs.create("first")
  local second = tabs.create("second")
  vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(first.timeline_tab))
  tabs.host:defer(rpc.session.list)
  keymap.invoke("<leader>l", { window = second.composer_win })
  local pending = tabs.host:take(rpc.session.list)
  local foo = tabs.create("foo")
  pending:reply({ tabs.snapshot("first").session })
  tabs.host:expect_no_request(rpc.session.resume)
  eq(vim.api.nvim_get_current_win(), foo.composer_win)
  tabs.failures:assert_none()
end

T["last forgets a missing destination without opening an unrelated chat"] = function()
  local tabs = session_tabs()
  local rpc = require("forge.rpc")
  local first = tabs.create("first")
  local second = tabs.create("second")
  vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(first.timeline_tab))
  tabs.host:respond(rpc.session.list, { tabs.snapshot("other").session })
  keymap.invoke("<leader>l", { window = second.composer_win })
  eq(require("forge.views.harness.session_visits").previous(second.session), nil)
  eq(vim.api.nvim_get_current_win(), second.composer_win)
  tabs.host:expect_no_request(rpc.session.resume)
  tabs.failures:assert_none()
end

T["session_picker_tabs"] = function()
  local tabs = session_tabs()
  local alpha = tabs.create("alpha")
  local bravo = tabs.create("bravo")
  local bravo_tab, bravo_presentation = bravo.timeline_tab, bravo.transcript_view
  local bravo_buffer_list = { bravo.transcript_buf, bravo.composer_buf }
  tabs.action(alpha, "bravo", "J", "n")
  wait_until(function() return tabs.deleted.bravo end, "picker did not delete bravo")
  local requests_at_deletion = tabs.requests.bravo
  wait_until(function() return not vim.api.nvim_tabpage_is_valid(bravo_tab) end,
    "the tab showing the deleted session stayed open")
  assert(bravo_presentation.closed, "the deleted session's presentation kept syncing")
  assert(tabs.registry.bravo == nil and tabs.session.harness_by_id.bravo == nil, "the deleted session stayed registered")
  for _, buffer in ipairs(bravo_buffer_list) do
    assert(not vim.api.nvim_buf_is_valid(buffer), "the deleted session retained its buffer")
  end
  assert(tabs.requests.bravo == requests_at_deletion,
    "the deleted session's presentation issued document reads after deletion")
  assert(not vim.api.nvim_eval_statusline(vim.o.tabline, { use_tabline = true, maxwidth = 300 }).str:find("bravo", 1, true),
    "a tab label still names the deleted session")
  tabs.picker.close(true)
  tabs.failures:assert_none()
end

T["session_picker_stop_failure_can_be_retried"] = function()
  local tabs = session_tabs()
  local alpha = tabs.create("alpha")
  local bravo = tabs.create("bravo")
  local bravo_tab = bravo.timeline_tab
  tabs.stop.fail_next = true

  tabs.action(alpha, "bravo", "S", "n")
  wait_until(function() return #tabs.stop.requests == 1 and #tabs.failures > 0 end,
    "session stop failure was not reported")
  eq(tabs.stop.requests[1].method, "session.active.stop")
  eq(tabs.stop.requests[1].session_id, "bravo")
  assert(vim.api.nvim_tabpage_is_valid(bravo_tab), "failed stop closed the session tab")
  assert(tabs.registry.bravo == bravo, "failed stop discarded the session view")
  assert(tabs.picker.is_open("sessions"), "failed stop closed the picker")
  eq(tabs.failures:messages(), { "mock stop failure" })

  tabs.picker.close(true)
  tabs.action(alpha, "bravo", "S", "n")
  wait_until(function() return #tabs.stop.requests == 2
      and not vim.api.nvim_tabpage_is_valid(bravo_tab) end,
    "a second stop did not close the selected session")
  eq(tabs.stop.requests[2].method, "session.active.stop")
  eq(tabs.stop.requests[2].session_id, "bravo")
  eq(bravo.timeline_tab, nil)
  eq(bravo.transcript_win, nil)
  eq(bravo.composer_win, nil)
  eq(bravo.host_error, "Session stopped")
  assert(tabs.registry.bravo == bravo, "stop discarded the composer needed for resume")
  assert(vim.api.nvim_buf_is_valid(bravo.composer_buf), "stop deleted the composer buffer")
  eq(tabs.failures:messages(), { "mock stop failure" })
end

T["a superseded hidden transcript cannot take focus or consume either draft"] = function()
  local tabs, rpc = session_tabs(), require("forge.rpc")
  local source = tabs.create("orchard")
  local navigation = require("forge.views.harness.session_navigation")
  buffer.set(source.composer_buf, { "Count trees" })
  local window, tab = source.transcript_win, source.timeline_tab
  tabs.host:defer(rpc.session.resume)
  navigation.resume("meadow", { open_mode = "current" })
  local first = tabs.host:take(rpc.session.resume)
  first:reply(tabs.attached(first, tabs.snapshot("meadow")))
  eq(vim.api.nvim_win_get_buf(window), source.transcript_buf)
  eq(tabs.session.selected_harness(), source)
  navigation.resume("river", { open_mode = "current" })
  local second = tabs.host:take(rpc.session.resume)
  second:reply(tabs.attached(second, tabs.snapshot("river")))
  wait_until(function() return tabs.registry.river.timeline_tab == tab end, "replacement did not settle")
  eq(tabs.session.selected_harness(), tabs.registry.river)
  eq(tabs.registry.meadow.timeline_tab, nil)
  eq(buffer.text(source.composer_buf), "Count trees")
  tabs.failures:assert_none()
end

T["retained_session_replaces_current_tab_with_draft_intact"] = function()
  local tabs = session_tabs()
  local charlie = tabs.create("charlie")
  local delta = tabs.create("delta")
  buffer.set(delta.composer_buf, { "delta draft" })
  assert(require("forge.shared.view_command_set").invoke(delta.command_set, "close", delta))
  assert(tabs.registry.delta == delta and vim.api.nvim_buf_is_valid(delta.composer_buf), "closing delta did not retain it")
  local charlie_tab = charlie.timeline_tab
  local charlie_tab_number = vim.api.nvim_tabpage_get_number(charlie_tab)
  local tab_count = #vim.api.nvim_list_tabpages()
  tabs.action(charlie, "delta", "<CR>")
  wait_until(function() return delta.transcript_view and delta.transcript_view.ready end,
    "delta did not open")
  assert(#vim.api.nvim_list_tabpages() == tab_count, "opening in the current tab changed the tab count")
  assert(delta.timeline_tab == charlie_tab and vim.api.nvim_tabpage_is_valid(charlie_tab),
    "opening in the current tab moved the session to a new tab")
  assert(vim.api.nvim_get_current_tabpage() == charlie_tab
    and vim.api.nvim_tabpage_get_number(charlie_tab) == charlie_tab_number, "the current tab changed position")
  assert(vim.api.nvim_win_get_buf(delta.composer_win) == delta.composer_buf
    and buffer.line(delta.composer_buf, 1) == "delta draft",
    "the retained session lost its draft")
  assert(tabs.session.harness == delta, "the current tab did not select the chosen session")
  tabs.failures:assert_none()
end

local function debug_sessions()
  local tabs = session_tabs({
    { id = "342:prompt", text = { "Original work" }, metadata = {
      target = {}, decoration = {}, editable_region = {}, transcript_exchange = "342",
    } },
  })
  local rpc = require("forge.rpc")
  local source = tabs.create("broken")
  tabs.host:respond(rpc.active.prompt_history_record, {})
  tabs.host:defer(rpc.session.new)
  tabs.host:defer(rpc.active.input_apply)
  return tabs, source, rpc
end

T["debug sends the failed transcript notice to a fresh tab while the source keeps working"] = function()
  local tabs, source, rpc = debug_sessions()
  activity.set_busy(source, true)
  source.status = { kind = "working" }
  source.transcript_view.failure = "Transcript synchronization failed: range row is outside block. Reopen Harness to retry."
  buffer.set(source.composer_buf, { "/debug" })
  require("forge.views.harness.commands").submit()
  local opening = tabs.host:take(rpc.session.new)
  eq(opening.spec.params.source_session_id, "broken")
  tabs.host:expect_no_request(rpc.active.input_apply)
  opening:reply(tabs.attached(opening, tabs.snapshot("debugging")))
  local sent = tabs.host:take(rpc.active.input_apply).spec
  eq(sent.session_id, "debugging")
  local prompt = sent.params.action.message.text
  assert(prompt:find("broken", 1, true) and prompt:find(source.transcript_view.failure, 1, true))
  assert(prompt:find("342", 1, true) and not prompt:find("Original work", 1, true))
  assert(prompt:find("harness_session_log", 1, true) and prompt:find("fix", 1, true))
  eq(vim.api.nvim_get_current_tabpage(), tabs.registry.debugging.timeline_tab)
  eq(vim.api.nvim_tabpage_is_valid(source.timeline_tab), true)
  eq(buffer.text(source.composer_buf), "")
  tabs.failures:assert_none()
end

T["debug captures the execution notice, user notes and screenshot before changing tabs"] = function()
  local tabs, source, rpc = debug_sessions()
  source.execution_notice = "Cannot publish the next update"
  buffer.set(source.composer_buf, { "/debug After Stop", "the status flickers" })
  require("forge.shared.prompt.attachment").restore(source.composer_buf, { "screenshot.png" })
  require("forge.views.harness.commands").submit()
  local opening = tabs.host:take(rpc.session.new)
  source.execution_notice = nil
  opening:reply(tabs.attached(opening, tabs.snapshot("debugging")))
  local message = tabs.host:take(rpc.active.input_apply).spec.params.action.message
  assert(message.text:find("Cannot publish the next update", 1, true))
  assert(message.text:find("After Stop\nthe status flickers", 1, true))
  eq(message.attachments, { "screenshot.png" })
  tabs.failures:assert_none()
end

T["debug restores the command when the host refuses the new session"] = function()
  local tabs, source, rpc = debug_sessions()
  buffer.set(source.composer_buf, { "/debug The view froze" })
  require("forge.views.harness.commands").submit()
  tabs.host:take(rpc.session.new):fail("Cannot create a new session")
  eq(vim.api.nvim_get_current_tabpage(), source.timeline_tab)
  eq(buffer.text(source.composer_buf), "/debug The view froze")
  tabs.host:expect_no_request(rpc.active.input_apply)
end

T["debug sends the host failure without first resuming the source"] = function()
  local tabs, source, rpc = debug_sessions()
  tabs.host:disconnect("Host exited unexpectedly")
  tabs.host:reconnect()
  buffer.set(source.composer_buf, { "/debug" })
  require("forge.views.harness.commands").submit()
  local opening = tabs.host:take(rpc.session.new)
  opening:reply(tabs.attached(opening, tabs.snapshot("debugging")))
  local sent = tabs.host:take(rpc.active.input_apply).spec
  eq(sent.session_id, "debugging")
  assert(sent.params.action.message.text:find("Host exited unexpectedly", 1, true))
  tabs.host:expect_no_request(rpc.session.resume)
end

T["debug keeps a newer draft in the destination and returns the unsent command"] = function()
  local tabs, source, rpc = debug_sessions()
  buffer.set(source.composer_buf, { "/debug The view froze" })
  require("forge.views.harness.commands").submit()
  local opening = tabs.host:take(rpc.session.new)
  local composer = vim.api.nvim_get_current_buf()
  buffer.set(composer, { "A newer draft" })
  opening:reply(tabs.attached(opening, tabs.snapshot("debugging")))
  wait_until(function() return buffer.text(source.composer_buf) ~= "" end, "debug command was lost")
  eq(buffer.text(composer), "A newer draft")
  eq(buffer.text(source.composer_buf), "/debug The view froze")
  tabs.host:expect_no_request(rpc.active.input_apply)
  tabs.failures:assert_none()
end

T["shift_enter_reopens_the_original_transcript_after_clear"] = function()
  local tabs = session_tabs()
  local rpc = require("forge.rpc")
  local original = tabs.create("original")
  local tab = original.timeline_tab
  tabs.host:respond(rpc.active.prompt_history_record, {})
  tabs.host:handle(rpc.session.new, function(request) request:reply(tabs.attached(request, tabs.snapshot("fresh"))) end)
  buffer.set(original.composer_buf, { "/clear" })
  require("forge.views.harness.commands").submit()
  wait_until(function()
    local fresh = tabs.registry.fresh
    return fresh and fresh.transcript_view and fresh.transcript_view.ready
  end, "/clear did not open the new chat", { errors = tabs.failures })
  tabs.action(tabs.registry.fresh, "original", "<S-CR>")
  wait_until(function()
    local owner = tabs.registry.original and tabs.registry.original.transcript_view
    return owner and (owner.ready or owner.sync_failure)
  end, "Shift+Enter did not open the original transcript", { errors = tabs.failures })
  local reopened = tabs.registry.original
  eq(reopened.transcript_view.sync_failure, nil)
  eq(buffer.line(reopened.transcript_buf, 1), "original transcript")
  eq(vim.api.nvim_get_current_tabpage(), reopened.timeline_tab)
  assert(reopened.timeline_tab ~= tab and tabs.registry.fresh.timeline_tab == tab)
end

T["late_clear_reply_cannot_replace_the_newer_session_or_draft"] = function()
  local tabs, rpc = session_tabs(), require("forge.rpc")
  local source = tabs.create("orchard")
  local harness = require("forge.views.harness")
  tabs.host:defer(rpc.session.new)
  harness.new_session("apples", { open_mode = "current" })
  local older = tabs.host:take(rpc.session.new)
  harness.new_session("pears", { open_mode = "current" })
  local newer = tabs.host:take(rpc.session.new)
  newer:reply(tabs.attached(newer, tabs.snapshot("pears")))
  wait_until(function() return tabs.registry.pears and tabs.registry.pears.transcript_view.ready end,
    "newer session did not open")
  local latest = tabs.registry.pears
  buffer.set(latest.composer_buf, { "Count ripe pears" })
  local stale = tabs.snapshot("apples")
  local requested = older.spec.params.attachment
  stale.attachment = { request_id = requested.request_id }
  older:reply(stale)
  eq(tabs.session.selected_harness(), latest)
  eq(buffer.text(latest.composer_buf), "Count ripe pears")
  eq(tabs.registry.apples, nil)
  eq(latest.timeline_tab, source.timeline_tab)
  assert(vim.iter(tabs.host.requests):any(function(request)
    return request.spec.method == rpc.method_name(rpc.active.document) and request.spec.session_id == "apples"
      and request.spec.params.operation == "close" and request.spec.params.document == requested.document_id
  end), "abandoned attachment was not released")
end

T["session_hidden_by_tabclose_reopens_in_place"] = function()
  local tabs = session_tabs()
  local echo = tabs.create("echo")
  local foxtrot = tabs.create("foxtrot")
  vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(echo.timeline_tab))
  local foxtrot_tab = foxtrot.timeline_tab
  local tab_count = #vim.api.nvim_list_tabpages()
  tabs.action(foxtrot, "echo", "<CR>")
  wait_until(function() return tabs.session.harness.session and tabs.session.harness.session.id == "echo" end,
    "echo did not open")
  assert(#vim.api.nvim_list_tabpages() == tab_count,
    ("opening a tab-closed session in the current tab changed the tab count from %d to %d")
      :format(tab_count, #vim.api.nvim_list_tabpages()))
  assert(vim.api.nvim_get_current_tabpage() == foxtrot_tab, "the tab-closed session opened outside the current tab")
  tabs.failures:assert_none()
end

T["opening_session_after_insert_leaves_composer_in_normal_mode"] = function()
  local tabs = session_tabs()
  local golf = tabs.create("golf")
  local hotel = tabs.create("hotel")
  local mode_command_list = {}
  local original_cmd = vim.cmd
  vim.cmd = setmetatable({}, {
    __index = original_cmd,
    __call = function(_, command)
      if type(command) == "string" and command:find("insert", 1, true) then
        mode_command_list[#mode_command_list + 1] = { command = command, window = vim.api.nvim_get_current_win() }
      end
      return original_cmd(command)
    end,
  })
  MiniTest.finally(function() vim.cmd = original_cmd end)
  local original_mode = vim.fn.mode
  vim.fn.mode = function() return "i" end
  vim.api.nvim_set_current_win(golf.composer_win)
  require("forge.views.harness.session_actions").open_session_picker()
  wait_until(function() return tabs.picker.is_open("sessions") end, "session picker did not open")
  vim.fn.mode = original_mode
  keymap.invoke("/")
  local hotel_picker = tabs.picker._state_for_test()
  buffer.set(hotel_picker.search_buf, { "hotel" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = hotel_picker.search_buf })
  mode_command_list = {}
  keymap.invoke("<CR>", { mode = "i" })
  wait_until(function() return tabs.session.harness == hotel and not tabs.picker.is_open() end, "hotel did not open")
  eq(vim.api.nvim_get_current_win(), hotel.composer_win)
  eq(vim.api.nvim_get_mode().mode, "n")
  eq(vim.tbl_filter(function(entry) return entry.command:find("^startinsert") end, mode_command_list), {},
    { fail_reason = "opening the chosen session should not schedule Insert mode" })
  tabs.failures:assert_none()
end

T["session_preview_preserves_transcript_view"] = function()
  local tabs = session_tabs()
  -- The preview draws over the transcript and leaves its window alone. Swapping the window's
  -- buffer closed the transcript's view, and the host discards a closed view's expanded sections,
  -- so closing the picker redrew the transcript with the user's expansions folded again.
  local india = tabs.create("india")
  tabs.create("juliet")
  local first_preview_request = #tabs.host.requests + 1
  vim.api.nvim_win_call(india.transcript_win, function() vim.fn.winrestview({ topline = 1, lnum = 1, col = 2 }) end)
  local india_view = vim.api.nvim_win_call(india.transcript_win, vim.fn.winsaveview)
  local window_buffer_list = {}
  local leave_group = vim.api.nvim_create_augroup("PreviewKeepsTranscript", { clear = true })
  vim.api.nvim_create_autocmd("BufWinLeave", { group = leave_group, buffer = india.transcript_buf,
    callback = function() window_buffer_list[#window_buffer_list + 1] = "left" end })
  ---@return string[]? lines of the float that previews a session, when one is shown
  local function preview_lines()
    for _, window in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
      local lines = vim.api.nvim_buf_get_lines(vim.api.nvim_win_get_buf(window), 0, -1, false)
      if vim.api.nvim_win_get_config(window).relative ~= "" and (lines[1] or ""):find("^preview ") then return lines end
    end
  end
  local function highlight(session_id)
    local search = tabs.picker._state_for_test().search_buf
    buffer.set(search, { session_id })
    vim.api.nvim_exec_autocmds("TextChangedI", { buffer = search })
  end
  vim.api.nvim_set_current_win(india.composer_win)
  require("forge.views.harness.session_actions").open_session_picker()
  wait_until(function() return tabs.picker.is_open("sessions") end, "session picker did not open")
  keymap.invoke("/")
  highlight("juliet")
  wait_until(function() return vim.deep_equal(preview_lines(), { "preview juliet" }) end,
    "the highlighted session was not previewed")
  eq(vim.api.nvim_win_get_buf(india.transcript_win), india.transcript_buf)
  -- The current session's own transcript is already on screen, so its entry shows no preview.
  highlight("india")
  wait_until(function() return preview_lines() == nil end, "the current session was previewed over itself")
  highlight("juliet")
  wait_until(function() return preview_lines() ~= nil end, "the preview did not return")
  tabs.picker.close(true)
  eq(preview_lines(), nil)
  vim.api.nvim_del_augroup_by_id(leave_group)
  local view_close_count = 0
  for index = first_preview_request, #tabs.host.requests do
    local spec = tabs.host.requests[index].spec
    if spec.session_id == "india" and spec.method == "session.active.document" and spec.params.operation == "close_view" then
      view_close_count = view_close_count + 1
    end
  end
  eq({ window_buffer_list, view_close_count }, { {}, 0 })
  eq(vim.api.nvim_win_get_buf(india.transcript_win), india.transcript_buf)
  local restored_view = vim.api.nvim_win_call(india.transcript_win, vim.fn.winsaveview)
  eq({ restored_view.topline, restored_view.lnum, restored_view.col }, { india_view.topline, india_view.lnum, india_view.col })
  tabs.failures:assert_none()
end
T["agent inspection shows reported built-ins without saved edits or guessed enablement"] = function()
  require("forge.infra.config").setup({})
  vim.o.columns, vim.o.lines = 140, 45
  local picker = require("forge.views.picker")
  local profiles = require("forge.views.harness.subagent_profiles")
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:defer(rpc.agent_profile_get)
  local state = require("forge.session").new_harness_state()
  state.session = { id = "test", provider = "mock" }
  local window = vim.api.nvim_get_current_win()
  MiniTest.finally(function() pcall(picker.close, false) end)
  local function inspect(discovery, sources)
    profiles.open(state, { control_win = window, window_list = { window } })
    local request = host:take(rpc.agent_profile_get)
    eq(request.spec.params, { reported = true })
    request:reply({ capabilities = { discovery = discovery }, sources = sources })
    return picker._state_for_test()
  end
  local view = inspect(true, {
    { id = "a", scope = "provider", name = "surveyor", description = "Map trails",
      path = vim.NIL, enabled = vim.NIL, defaults = { model = vim.NIL } },
    { id = "b", scope = "provider", name = "mapper", enabled = false, defaults = { model = "compact" } },
  })
  local line = buffer.line(view.buf, assert(buffer.find_row(view.buf, "surveyor")))
  assert(line:find("Map trails", 1, true) and not line:find("○") and not line:find("●"), line)
  eq(buffer.find_row(view.buf, "○ mapper.*compact", { pattern = true }) ~= nil, true)
  eq(#(view.spec.action_list or {}), 0)
  keymap.invoke("<CR>", { buffer = view.buf })
  eq(picker.is_open("subagent-profiles"), true)
  assert(buffer.find_row(view.buf, "Read only"))
  assert(buffer.find_row(view.buf, "Back to agents"))
  host:expect_no_request(rpc.agent_profile_save)
  picker.close(false)
  view = inspect(false, {})
  eq(buffer.find_row(view.buf, "Agent discovery is unavailable") ~= nil, true)
  picker.close(false)
  view = inspect(true, {})
  eq(buffer.find_row(view.buf, "The provider reported no agents") ~= nil, true)
end

T["live-only fork suggestions offer fork and aside without historical fork"] = function()
  local state = require("forge.session").harness
  state.capability = { live_fork = true, native_fork = false }
  local source = require("forge.views.harness.suggestions.prompt_commands").new()
  local labels = {}
  source:get_completions({ line = "/", cursor = { 1, 1 } }, function(reply)
    for _, item in ipairs(reply.items) do
      labels[item.label] = true
    end
  end)
  eq({ labels["/fork"], labels["/btw"], labels["/fork-at"] or false }, { true, true, false })
end

T["agent suggestions exclude manual assignment and hidden configuration"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:defer(rpc.agent_profile_get)
  local source = require("forge.views.harness.suggestions.prompt_commands").new()
  local items
  local function complete(line)
    source:get_completions({ line = line, cursor = { 1, #line } }, function(reply) items = reply.items end)
  end
  complete("/agents edit ")
  local request = host:take(rpc.agent_profile_get)
  eq(request.spec.params, { reported = true })
  request:reply({ sources = { { name = "teller", enabled = false, description = "Count parcels" } } })
  eq(items[1].label, "teller")
  complete("/agents spawn ")
  eq(items, {})
  require("forge.session").harness.session = { provider = "antigravity", id = "other" }
  complete("/agents edit ")
  eq(items, {})
  eq(#host.requests, 1)
  eq(require("forge.shared.prompt.slash_command").parse("/agents spawn").kind, "invalid")
end

T["agent name suggestions discard a previous binding and omit ambiguous names"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:defer(rpc.agent_profile_get)
  local source = require("forge.views.harness.suggestions.prompt_commands").new()
  local state = require("forge.session").harness
  state.session = { id = "warehouse", provider = "mock" }
  local line = "/agents edit "
  local function complete(epoch)
    state.runtime_epoch = epoch
    local result = {}
    source:get_completions({ line = line, cursor = { 1, #line } }, function(reply)
      result.labels = vim.tbl_map(function(item) return item.label end, reply.items)
    end)
    return result, host:take(rpc.agent_profile_get)
  end
  local stale, old_request = complete("first")
  local current, request = complete("second")
  request:reply({ sources = { { name = "sorter" }, { name = "packer" }, { name = "sorter" } } })
  old_request:reply({ sources = { { name = "courier" } } })
  eq(stale.labels, {})
  eq(current.labels, { "packer" })
end

local function agent_preferences(controls, initial, catalog_error, direct)
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, false) end)
  local source = vim.tbl_extend("force", { id = "orchard/scout", name = "scout", capabilities = controls,
    defaults = { model = "atlas" }, overrides = {} }, initial or {})
  local catalog = { capabilities = { discovery = true }, sources = { source } }
  host:respond(rpc.agent_profile_get, catalog)
  host:respond(rpc.provider_model_pin_list, {})
  host:defer(rpc.agent_profile_save)
  if catalog_error then
    host:handle(rpc.active.provider_model_list, function(request) request:fail(catalog_error) end)
  else
    host:respond(rpc.active.provider_model_list, {
      { id = "atlas", reasoning = { "low", "medium" }, description = "Map trails", vision = true },
      { id = "pocket", reasoning = { "high" } },
    })
  end
  local state = require("forge.session").new_harness_state()
  state.session = { id = "orchard", provider = "mock" }
  local window = vim.api.nvim_get_current_win()
  require("forge.views.harness.subagent_profiles").open(state, { control_win = window, window_list = { window } })
  local function press(key) keymap.invoke(key, { buffer = picker._state_for_test().buf }) end
  press(controls.model and not direct and "<Tab>" or "<CR>")
  return { buf = picker._state_for_test().buf, press = press, catalog = catalog, save = function() return host:take(rpc.agent_profile_save) end }
end

T["native agent effort follows the selected model and saves a single override"] = function()
  local scene = agent_preferences({ effort = true })
  scene.press("<CR>")
  assert(buffer.find_row(scene.buf, "medium"))
  eq(buffer.find_row(scene.buf, "high"), nil)
  scene.press("<Down>")
  scene.press("<CR>")
  local save = scene.save()
  eq(save.spec.params, { reported = true, id = "orchard/scout", field = "effort", value = "low" })
  local source = scene.catalog.sources[1]
  source.pending, source.overrides.effort = true, "low"
  save:reply(scene.catalog)
  assert(buffer.find_row(scene.buf, "Pending"))
  scene.press("<CR>")
  scene.press("<CR>")
  scene.press("<CR>")
  eq(scene.save().spec.params, { reported = true, id = "orchard/scout", field = "effort" })
end

T["native agent disable preserves false without exposing unsupported choices"] = function()
  local scene = agent_preferences({ enablement = true })
  eq(buffer.find_row(scene.buf, "Model"), nil)
  eq(buffer.find_row(scene.buf, "Thinking"), nil)
  scene.press("<CR>")
  scene.press("<Down>")
  scene.press("<Down>")
  scene.press("<CR>")
  eq(scene.save().spec.params, { reported = true, id = "orchard/scout", field = "enabled", value = false })
end

T["native agent models come from the session catalog"] = function()
  local scene = agent_preferences({ model = true }, nil, nil, true)
  assert(buffer.find_row(scene.buf, "atlas"))
  assert(buffer.find_row(scene.buf, "pocket"))
  assert(buffer.find_row(scene.buf, "Map trails"))
  eq(buffer.find_row(scene.buf, "Reasoning"), nil)
  scene.press("<Down>")
  scene.press("<CR>")
  eq(scene.save().spec.params, { reported = true, id = "orchard/scout", field = "model", value = "pocket" })
end

T["agent model picker saves reasoning together and returns to the agent"] = function()
  local scene = agent_preferences({ model = true, effort = true }, nil, nil, true)
  local picker = require("forge.views.picker")
  local page = picker._state_for_test().spec.page_list[1]
  eq(page.title, "Select Model")
  eq(page.column_headers, { "Model", "Reasoning", "Vision", "Description" })
  scene.press("<Right>")
  scene.press("<CR>")
  local save = scene.save()
  eq(save.spec.params, { reported = true, id = "orchard/scout", field = "selection",
    value = { model = "atlas", effort = "medium" } })
  scene.catalog.sources[1].overrides = { model = "atlas", effort = "medium" }
  save:reply(scene.catalog)
  assert(picker.is_open("subagent-profiles"))
  assert(buffer.find_row(picker._state_for_test().buf, "medium"))
  scene.press("<BS>")
  eq(scene.save().spec.params, { reported = true, id = "orchard/scout", field = "selection" })
end

T["leaving the agent model picker returns to availability without saving a model"] = function()
  local scene = agent_preferences({ model = true, enablement = true }, { enabled = true }, nil, true)
  scene.press("<Esc>")
  local picker = require("forge.views.picker")
  wait_until(function() return picker.is_open("subagent-profiles") end, "agent list did not reopen")
  scene.press("<Space>")
  eq(scene.save().spec.params, { reported = true, id = "orchard/scout", field = "enabled", value = false })
end

T["a failed catalog refresh still allows clearing a stale agent model"] = function()
  local scene = agent_preferences({ model = true }, { overrides = { model = "retired" } }, "Catalog offline")
  assert(buffer.find_row(scene.buf, "Catalog offline"))
  scene.press("<CR>")
  scene.press("<CR>")
  eq(scene.save().spec.params, { reported = true, id = "orchard/scout", field = "model" })
end

T["agent model selectors must also be available to the session"] = function()
  local scene = agent_preferences({ model = true, model_ids = { "pocket", "meadow" } }, nil, nil, true)
  assert(buffer.find_row(scene.buf, "pocket"))
  eq(buffer.find_row(scene.buf, "atlas"), nil)
  eq(buffer.find_row(scene.buf, "meadow"), nil)
end

T["a saved agent model narrows thinking choices even without a source file"] = function()
  local scene = agent_preferences({ model = true, effort = true }, {
    path = vim.NIL, enabled = false, overrides = { model = "pocket" }, applied = { model = "atlas" }, pending = true,
  })
  assert(buffer.find_row(scene.buf, "Applied"))
  scene.press("<Down>")
  scene.press("<CR>")
  assert(buffer.find_row(scene.buf, "high"))
  eq(buffer.find_row(scene.buf, "medium"), nil)
  scene.press("<Down>")
  scene.press("<CR>")
  eq(scene.save().spec.params, { reported = true, id = "orchard/scout", field = "effort", value = "high" })
end

T["a stale agent model allows resetting thinking without guessing a level"] = function()
  local scene = agent_preferences({ model = true, effort = true }, {
    overrides = { model = "retired", effort = "intensive" },
  })
  assert(buffer.find_row(scene.buf, "retired"))
  scene.press("<Down>")
  scene.press("<CR>")
  assert(buffer.find_row(scene.buf, "Inherit provider default"))
  eq(buffer.find_row(scene.buf, "medium"), nil)
  scene.press("<CR>")
  eq(scene.save().spec.params, { reported = true, id = "orchard/scout", field = "effort" })
end

T["resetting a saved model restores the role's thinking levels"] = function()
  local scene = agent_preferences({ model = true, effort = true }, { overrides = { model = "pocket" } })
  scene.press("<BS>")
  local save = scene.save()
  eq(save.spec.params, { reported = true, id = "orchard/scout", field = "model" })
  scene.catalog.sources[1].overrides = {}
  save:reply(scene.catalog)
  scene.press("<Tab>")
  scene.press("<Down>")
  scene.press("<CR>")
  assert(buffer.find_row(scene.buf, "medium"))
  eq(buffer.find_row(scene.buf, "high"), nil)
end

T["pending availability distinguishes a disabled choice from the provider default"] = function()
  local scene = agent_preferences({ enablement = true }, {
    enabled = true, defaults = { enabled = true }, overrides = { enabled = false }, pending = true,
  })
  local row = buffer.line(scene.buf, assert(buffer.find_row(scene.buf, "Availability")))
  assert(row:find("Enabled +Disabled"), row)
  scene.press("<CR>")
  scene.press("<CR>")
  eq(scene.save().spec.params, { reported = true, id = "orchard/scout", field = "enabled" })
end

local function selected_tab(window)
  for _, chunk in ipairs(vim.api.nvim_win_get_config(window).title) do
    if chunk[2] == "ForgePickerSelected" then return chunk[1] end
  end
end

local function usage_fixture(provider, lines)
  local session = require("forge.session")
  local state = session.new_harness_state()
  require("forge.infra.config").setup({})
  vim.o.columns = 150
  vim.o.lines = lines or 110
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win =
    require("forge.views.harness.layout").open("usage")
  state.session = { id = "usage-session", provider = provider, model = "default" }
  state.activity = { revision = 1, phase = "working", foreground_id = "existing-turn" }
  state.command_set = { order = {}, action_by_id = {} }
  session.select_harness(state)
  vim.api.nvim_set_current_win(state.composer_win)
  MiniTest.finally(function()
    if state.provider_usage_panel then pcall(state.provider_usage_panel.close) end
  end)
  buffer.set(state.composer_buf, { "/usage" })
  require("forge.views.harness.commands").submit()
  local window = vim.api.nvim_get_current_win()
  local host = require("forge.views.picker.layout").host_bounds({ state.transcript_win, state.composer_win })
  eq(vim.api.nvim_win_get_height(window), math.max(12, math.floor(host.height * 0.3) - 2))
  return state, window, vim.api.nvim_get_current_buf()
end

T["usage_draws_quota_and_earned_reset_counts"] = function()
  local now = os.time()
  local expiry = os.time({ year = 2030, month = 1, day = 5, hour = 12 })
  local rpc = require("forge.rpc")
  local mock = mock_client.new()
  mock:respond(rpc.session.usage_tokens_get, mock_client.recording("session-token-spend.json"))
  mock:respond(rpc.active.provider_usage_get, {
    plan = "ChatGPT Pro",
    source = "queried",
    session_usage = { { amount = "12.4", unit = "credits", estimated = true } },
    groups = { { active = true, windows = {
      { id = "credits", label = "Credits", balance = { remaining = "42.125", unit = "credits" } },
      { label = "5-hour", duration_minutes = 300, remaining_fraction = 0.73, resets_at = now + 7200 },
      { label = "Weekly", duration_minutes = 10080, remaining_fraction = 0.61, resets_at = now + 172800 },
      { label = "Monthly" },
      { label = "Elapsed", remaining_fraction = 0.84, resets_at = now - 60 },
    } } },
    earned_resets = { available_count = 3, expiries = { expiry, vim.NIL, expiry + 3600 } },
  })
  local requests = mock.requests
  local state, panel_win, panel_buf = usage_fixture("codex")
  eq(require("forge.views.picker").is_open(), true)
  eq(requests[1].spec.session_id, "usage-session")
  eq(#requests, 1)
  eq(buffer.text(state.composer_buf), "")
  eq(#state.pending_submit, 0)
  eq(state.activity.foreground_id, "existing-turn")
  eq(buffer.find_row(panel_buf, "Codex · ChatGPT Pro") ~= nil, true)
  local lines = buffer.lines(panel_buf)
  eq(buffer.find_row(panel_buf, "Account limits") ~= nil, true)
  eq(buffer.find_row(panel_buf, "Session tokens"), nil)
  eq(buffer.find_row(panel_buf, "Provider session"), nil)
  local weekly_row = assert(buffer.find_row(panel_buf, "Weekly"))
  eq(lines[weekly_row]:find("61% left", 1, true) ~= nil, true)
  eq(lines[weekly_row]:find("Resets in", 1, true) ~= nil, true)
  local credits_row = assert(buffer.find_row(panel_buf, "Credits"))
  eq(weekly_row < credits_row, true)
  eq(lines[credits_row]:match("^%s+Credits%s+(.+)$"), "42.125 left")
  local reset_row = assert(buffer.find_row(panel_buf, "Resets in"))
  local reset_column = assert(lines[reset_row]:find("Resets in", 1, true))
  eq(vim.fn.strdisplaywidth(lines[reset_row]:sub(1, reset_column - 1)), #(lines[reset_row + 1]:match("^%s*") or ""))
  local earned_row = assert(buffer.find_row(panel_buf, "Earned resets"))
  eq(lines[earned_row - 1], "")
  eq(lines[earned_row]:match("^%s+Earned resets%s+(.+)$"), "3 available")
  eq(lines[earned_row + 1]:find("2 expire", 1, true), lines[earned_row]:find("3 available", 1, true))
  local monthly = assert(buffer.find_row(panel_buf, "Monthly"))
  eq(vim.trim(lines[monthly]), "Monthly")
  for _, text in ipairs({
    "███████░░░  73% left", "Awaiting refresh", "1 without a reported expiry",
  }) do
    eq(buffer.find_row(panel_buf, text) ~= nil, true)
  end
  eq(buffer.text(panel_buf):lower():find("unavailable", 1, true), nil)
  local winbar = vim.wo[state.transcript_win].winbar
  eq(winbar:find("73%", 1, true), nil)
  eq(winbar:find("resets available", 1, true), nil)
  local namespace = vim.api.nvim_get_namespaces().ForgePicker
  eq(selected_tab(panel_win), "Overview")
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(panel_buf, namespace, 0, -1, { details = true })) do
    eq(mark[4].hl_group == "ForgePickerSelected", false)
    eq(mark[4].line_hl_group == "ForgePickerSelectedLine", false)
  end
  local cursor = vim.api.nvim_win_get_cursor(panel_win)
  vim.cmd.normal("j")
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = panel_buf })
  eq(vim.api.nvim_win_get_cursor(panel_win), cursor)
  local bindings = { window = panel_win, buffer = panel_buf }
  keymap.invoke("<Right>", bindings)
  wait_until(function() return buffer.find_row(panel_buf, "Subagents") end, "Session totals were not shown")
  eq(selected_tab(panel_win), "By session")
  eq(buffer.find_row(panel_buf, "Account limits"), nil)
  eq(#requests, 2)
  eq(requests[2].spec.session_id, "usage-session")
  eq(requests[2].spec.method, "session.usage.tokens.get")
  lines = buffer.lines(panel_buf)
  local token_row = assert(buffer.find_row(panel_buf, "Session tokens"))
  eq(vim.split(vim.trim(lines[token_row + 1]), "%s%s+"), { "Total", "84", "12" })
  eq(vim.split(vim.trim(lines[token_row + 2]), "%s%s+"), { "Main agent", "52", "8" })
  eq(vim.split(vim.trim(lines[token_row + 3]), "%s%s+"), { "Subagents", "32", "4" })
  local session_row = assert(buffer.find_row(panel_buf, "12.4 credits used"))
  eq(lines[session_row]:match("^%s+Provider session%s+(.+)$"), "12.4 credits used · Provider estimate")
  keymap.invoke("<Left>", bindings)
  eq(buffer.find_row(panel_buf, "Weekly") ~= nil, true)
  keymap.invoke("<Esc>", bindings)
  eq(vim.api.nvim_win_is_valid(panel_win), false)
  eq(vim.api.nvim_get_current_win(), state.composer_win)
end

T["usage_keeps_claude_limits_and_additional_usage_visible"] = function()
  local rpc = require("forge.rpc")
  local mock = mock_client.new()
  mock:defer(rpc.session.usage_tokens_get)
  mock:respond(rpc.active.provider_usage_get, {
    source = "observed",
    session_usage = { { amount = "1.2345", unit = "usd", estimated = true } },
    groups = { { windows = {
      { label = "5-hour", remaining_fraction = 0.60 },
      { label = "Weekly", remaining_fraction = 0.80, resets_at = 1893456000 },
      { label = "Weekly (Sonnet)", remaining_fraction = 0.90 },
      {
        label = "Extra usage", status = "unlimited", resets_at = 1893456000,
        additional_usage = { allowed = true },
      },
    } } },
  })
  local _, panel_win, panel_buf = usage_fixture("claude")
  for _, text in ipairs({
    "Latest provider observation", "Weekly (Sonnet)", "80% left", "Unlimited", "Allowed",
  }) do
    eq(buffer.find_row(panel_buf, text) ~= nil, true, { fail_reason = text })
  end
  local extra = assert(buffer.find_row(panel_buf, "Extra usage"))
  eq(buffer.line(panel_buf, extra):find("Resets in", 1, true) ~= nil, true)
  keymap.invoke("<Right>", { window = panel_win, buffer = panel_buf })
  eq(buffer.find_row(panel_buf, "$1.2345 USD used · Provider estimate") ~= nil, true)
end

T["usage_shows_antigravity_model_group_quotas"] = function()
  local rpc = require("forge.rpc")
  local mock = mock_client.new()
  mock:respond(rpc.active.provider_usage_get, {
    plan = "Pro",
    source = "queried",
    session_usage = {},
    groups = {
      { label = "Gemini Models", active = true, windows = {
        { label = "Weekly Limit Remaining", remaining_fraction = 0.75 },
        { label = "Five Hour Limit Remaining", remaining_fraction = 0.50, resets_at = 1893456000 },
      } },
      { label = "Other Models", windows = {
        { label = "Five Hour Limit Remaining", remaining_fraction = 0.94 },
      } },
    },
  })
  local _, _, panel_buf = usage_fixture("antigravity")
  eq(buffer.find_row(panel_buf, "Antigravity · Pro") ~= nil, true)
  eq(buffer.find_row(panel_buf, "Gemini Models · Active model") ~= nil, true)
  local weekly = assert(buffer.find_row(panel_buf, "Weekly Limit Remaining"))
  eq(vim.split(vim.trim(buffer.line(panel_buf, weekly)), "%s%s+"), { "Weekly Limit Remaining", "████████░░", "75% left" })
  eq(buffer.find_row(panel_buf, "Resets in") ~= nil, true)
  eq(buffer.find_row(panel_buf, "Other Models") ~= nil, true)
  eq(buffer.text(panel_buf):lower():find("unavailable", 1, true), nil)
end

T["health_compares_saved_model_timings"] = function()
  local rpc = require("forge.rpc")
  local mock = mock_client.new()
  mock:defer(rpc.session.performance_get)
  local session = require("forge.session")
  local state = session.new_harness_state()
  require("forge.infra.config").setup({})
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win =
    require("forge.views.harness.layout").open("health")
  state.session = { id = "incident", provider = "codex", model = "gpt-6-luna" }
  state.activity = { revision = 1, phase = "working", foreground_id = "existing-turn" }
  state.command_set = { order = {}, action_by_id = {} }
  session.select_harness(state)
  vim.api.nvim_set_current_win(assert(state.composer_win))
  buffer.set(assert(state.composer_buf), { "/health" })
  require("forge.views.harness.commands").steer_submit()
  local request = mock:take(rpc.session.performance_get)
  eq(request.spec, { method = "session.performance.get", session_id = "incident", params = {} })
  request:reply({
    { provider = "codex", model = "gpt-6-luna", thinking = "medium", service_tier = "fast",
      session = { first_output_ms = 5700, first_tool_ms = 168640 },
      day = { first_output_ms = 1190, first_tool_ms = 3020, final_output_ms = 51650 },
      week = { first_output_ms = 1190, final_output_ms = 51650 },
      month = { final_output_ms = 53750, tps = 69.6 } },
    { provider = "antigravity", model = "gemini-4-neon", thinking = "high",
      session = { first_output_ms = 10 }, day = {}, week = {} },
  })
  local picker = assert(require("forge.views.picker")._state_for_test())
  eq(picker.spec.page_navigation, nil)
  eq(#picker.spec.page_list, 1)
  local page = assert(picker.spec.page_list[1])
  eq(page.column_headers, { "", "Session", "Day", "Wk", "Month" })
  eq(page.option_list[1].section, "gpt-6-luna · Med · Fast")
  eq(page.option_list[2].columns, { "First tool", "2m 48.6s", "3.0s", "—", "—" })
  eq(page.option_list[3].columns, { "Final output", "—", "51.7s", "51.7s", "53.8s" })
  eq(page.option_list[4].columns, { "TPS", "—", "—", "—", "70" })
  eq(page.option_list[5].section, "gemini-4-neon · High")
  eq(buffer.find_row(picker.buf, "gpt-6-luna · Med · Fast") ~= nil, true)
end

T["health_switches_to_native_tps_for_supported_providers"] = function()
  local rpc = require("forge.rpc")
  local mock = mock_client.new()
  mock:defer(rpc.session.performance_get)
  local win = vim.api.nvim_get_current_win()
  require("forge.views.harness.health_picker").open({ window_list = { win }, control_win = win }, "incident")
  mock:take(rpc.session.performance_get):reply({
    { provider = "claude", model = "opus", native_timing_supported = true,
      session = { tps = 80, native_tps = 60 }, day = { tps = 77 }, week = {}, month = {} },
    { provider = "codex", model = "luna", session = { tps = 70 }, day = {}, week = {} },
  })
  local picker = assert(require("forge.views.picker")._state_for_test())
  eq(picker.spec.page_navigation, "tabs")
  local estimated, native = unpack(picker.spec.page_list)
  eq(estimated.title, "Estimated")
  eq(estimated.option_list[4].columns, { "TPS", "80", "77", "—", "—" })
  eq(estimated.option_list[5].section, "luna")
  eq(native.title, "Native")
  eq(#native.option_list, 4)
  eq(native.option_list[4].columns, { "TPS", "60", "—", "—", "—" })
  keymap.invoke("]", { buffer = picker.buf })
  eq(picker.state.page_index, 2)
  eq(buffer.find_row(picker.buf, "luna"), nil)
  keymap.invoke("[", { buffer = picker.buf })
  eq(picker.state.page_index, 1)
  eq(buffer.find_row(picker.buf, "luna") ~= nil, true)
end

T["usage_formats_copilot_credits_in_thousands"] = function()
  local rpc = require("forge.rpc")
  local mock = mock_client.new()
  mock:defer(rpc.active.usage_billing_get)
  mock:defer(rpc.session.usage_tokens_get)
  mock:respond(rpc.active.provider_usage_get, {
    source = "queried",
    session_usage = {
      { amount = "36.34147", unit = "ai_credits" },
      { amount = "2", unit = "premium_requests" },
    },
    groups = { { windows = {
      {
        label = "Monthly",
        remaining_fraction = 0.72,
        resets_at = 1893456000,
        balance = { used = "420", allowance = "1500", remaining = "1080", unit = "AI credits" },
        additional_usage = { balance = { used = "0.75", unit = "AI credits" } },
      },
      { label = "Legacy", balance = { used = "5", unit = "premium requests" } },
    } } },
  })
  local _, panel_win, panel_buf = usage_fixture("copilot")
  local lines = buffer.lines(panel_buf)
  for _, text in ipairs({
    "0.42k of 1.50k credits used",
    "1.08k left",
    "5 premium requests used",
  }) do
    local row = buffer.find_row(panel_buf, text)
    eq(row ~= nil, true)
    eq(vim.trim(buffer.lines(panel_buf)[row]), text)
  end
  local additional_row = assert(buffer.find_row(panel_buf, "Additional usage"))
  eq(lines[additional_row]:match("^%s+Additional usage%s+(.+)$"), "<0.01k credits used")
  local monthly = assert(buffer.find_row(panel_buf, "Monthly"))
  eq(lines[monthly]:find("Resets in", 1, true) ~= nil, true)
  eq(buffer.find_row(panel_buf, "Provider session"), nil)
  keymap.invoke("<Right>", { window = panel_win, buffer = panel_buf })
  local session_row = assert(buffer.find_row(panel_buf, "0.04k credits used"))
  lines = buffer.lines(panel_buf)
  eq(lines[session_row]:match("^%s+Provider session%s+(.+)$"), "0.04k credits used")
  eq(vim.trim(lines[session_row + 1]), "2 premium requests used")
end

T["usage_compacts_unlimited_copilot_windows_without_hiding_overage"] = function()
  local rpc = require("forge.rpc")
  local mock = mock_client.new()
  mock:defer(rpc.active.usage_billing_get)
  mock:defer(rpc.session.usage_tokens_get)
  mock:respond(rpc.active.provider_usage_get, {
    source = "queried",
    session_usage = {},
    groups = { { windows = {
      {
        label = "Chat", status = "unlimited", resets_at = 1893456000,
        balance = { used = "0", unit = "AI credits" },
        additional_usage = { allowed = false, balance = { used = "0.0", unit = "AI credits" } },
      },
      { label = "Completions", status = "unlimited", resets_at = 1893456000 },
      {
        label = "Monthly", status = "unlimited", resets_at = 1893456000,
        balance = { used = "9.995", unit = "AI credits" },
        additional_usage = { allowed = true, balance = { used = "0.004", unit = "AI credits" } },
      },
    } } },
  })
  local _, _, panel_buf = usage_fixture("copilot")
  local lines = buffer.lines(panel_buf)
  local account_row = assert(buffer.find_row(panel_buf, "Account limits"))
  eq(vim.tbl_map(function(line) return vim.trim(line):gsub("%s%s+", " ") end, {
    lines[account_row + 1], lines[account_row + 2], lines[account_row + 3], lines[account_row + 4],
  }), { "Chat Unlimited", "Completions Unlimited", "Monthly Unlimited · 0.01k credits used",
    "Additional usage <0.01k credits used" })
  eq(buffer.find_row(panel_buf, "Resets in"), nil)
  eq(buffer.find_row(panel_buf, "Allowed"), nil)
end

T["usage_loads_profile_and_token_type_tabs_on_demand"] = function()
  local report = vim.json.decode(table.concat(vim.fn.readfile(
    "nvim/plugins/forge/tests/fixtures/protocol/session-usage-breakdown.json"), "\n"))
  local unattributed = vim.deepcopy(report.model.rows[1])
  unattributed.name = "Unattributed"
  unattributed.tokens = { { partial = true }, { partial = true } }
  unattributed.credits = { amount = 0, complete = true }
  table.insert(report.model.rows, 1, unattributed)
  report.overview = report.model
  local rpc = require("forge.rpc")
  local mock = mock_client.new()
  mock:respond(rpc.active.provider_usage_get, { source = "queried", session_usage = {}, groups = {} })
  mock:respond(rpc.session.usage_tokens_get, mock_client.recording("session-token-spend.json"))
  mock:handle(rpc.session.usage_breakdown_get, function(request)
    local stored = vim.deepcopy(report[request.spec.params.view])
    for _, entry in ipairs(vim.list_extend({ stored.total, stored.main, stored.subagents }, stored.rows)) do
      entry.credits = { complete = false }
    end
    stored.token_credits = nil
    request:reply(stored)
  end)
  mock:handle(rpc.active.usage_billing_get, function(request)
    if request.spec.params.view == "model" then return end
    local invoice = vim.deepcopy(report[request.spec.params.view])
    if request.spec.params.view == "profile" then
      for _, row in ipairs(invoice.rows) do
        if row.name == "explore" then row.tokens[1].count = "999000" end
      end
    end
    request:reply(invoice)
  end)
  local requests = mock.requests
  report.token_type.total.tokens[5].partial = true
  local state, win, buf = usage_fixture("copilot")
  local bindings = { window = win, buffer = buf }
  local host = require("forge.views.picker.layout").host_bounds({ state.transcript_win, state.composer_win })
  local height = vim.api.nvim_win_get_height(win)
  eq(height, math.floor(host.height * 0.3) - 2)
  eq(#requests, 1)
  eq(selected_tab(win), "Overview")
  keymap.invoke("<Right>", bindings)
  wait_until(function() return buffer.find_row(buf, "0.04") end, "Session credits were not shown")
  local session_tokens = assert(buffer.find_row(buf, "Session tokens"))
  eq(vim.split(vim.trim(buffer.line(buf, session_tokens)), "%s%s+"), { "Session tokens", "Input", "Output", "Credits" })
  eq(buffer.find_row(buf, "Tokens and credits in thousands") ~= nil, true)
  eq(buffer.find_row(buf, "Account limits"), nil)
  eq(#requests, 3)
  eq(requests[3].spec.params.view, "overview")
  keymap.invoke("<Right>", bindings)
  wait_until(function() return buffer.find_row(buf, "model-a") ~= nil end, "Model usage was not shown")
  eq(requests[4].spec.method, "session.usage.breakdown.get")
  eq(requests[5].spec.method, "session.active.usage.billing.get")
  mock:take(rpc.active.usage_billing_get):fail("provider billing failed")
  eq(buffer.find_row(buf, "model-a") ~= nil, true)
  eq(buffer.find_row(buf, "Unattributed"), nil)
  eq(vim.api.nvim_win_get_height(win), height)
  keymap.invoke("<Right>", bindings)
  wait_until(function() return buffer.find_row(buf, "explore") ~= nil end, "Profile usage was not shown")
  local profile = assert(buffer.find_row(buf, "explore"))
  eq(vim.split(vim.trim(buffer.line(buf, profile)), "%s%s+"),
    { "explore", "0", "0", "0.01", "33.7%" })
  eq(buffer.find_row(buf, "main") ~= nil, true)
  eq(buffer.find_row(buf, "Account limits"), nil)
  keymap.invoke("<Right>", bindings)
  wait_until(function() return buffer.find_row(buf, "Cache hit rate") ~= nil end, "Token detail was not shown")
  eq(buffer.find_row(buf, "50.00%") ~= nil, true)
  local cache_row = assert(buffer.find_row(buf, "Cache hit rate (0 / 1)"))
  eq(buffer.line(buf, cache_row + 1), "")
  eq(buffer.find_row(buf, "Partial"), nil)
  eq(vim.api.nvim_win_get_height(win), height)
  local input = assert(buffer.find_row(buf, "25.0%"))
  eq(vim.split(vim.trim(buffer.line(buf, input)), "%s%s+"), { "Input", "1", "0", "0", "0.01", "25.0%" })
  keymap.invoke("<Left>", bindings)
  eq(buffer.find_row(buf, "explore") ~= nil, true)
  eq(#requests, 9)
end

T["usage_leaves_missing_codex_measurements_blank"] = function()
  local report = vim.json.decode(table.concat(vim.fn.readfile(
    "nvim/plugins/forge/tests/fixtures/protocol/session-usage-breakdown.json"), "\n"))
  report.model.rows[1].tokens[2] = { partial = true }
  for _, scope in ipairs({ "total", "main", "subagents" }) do
    report.token_type[scope].cache_writes = { partial = true }
  end
  local rpc = require("forge.rpc")
  local mock = mock_client.new()
  mock:respond(rpc.active.provider_usage_get, { source = "queried", session_usage = {}, groups = {} })
  mock:defer(rpc.session.usage_tokens_get)
  mock:handle(rpc.session.usage_breakdown_get, function(request) request:reply(report[request.spec.params.view]) end)
  local _, win, buf = usage_fixture("codex")
  local bindings = { window = win, buffer = buf }
  for _, content in ipairs({ "By session", "model-a", "explore", "Cache hit rate" }) do
    keymap.invoke("<Right>", bindings)
    if content == "By session" then
      eq(selected_tab(win), content)
    else
      wait_until(function() return buffer.find_row(buf, content) ~= nil end, content .. " was not shown")
    end
    eq(buffer.find_row(buf, "Credits"), nil)
    eq(buffer.find_row(buf, "Share"), nil)
    eq(buffer.text(buf):lower():find("unavailable", 1, true), nil)
    if content == "model-a" then
      local model = assert(buffer.find_row(buf, "model-a"))
      eq(vim.split(vim.trim(buffer.line(buf, model)), "%s%s+"), { "model-a", "0" })
    end
  end
  local cache_writes = assert(buffer.find_row(buf, "Cache writes"))
  eq(vim.trim(buffer.line(buf, cache_writes)), "Cache writes")
  eq(buffer.find_row(buf, "Reasoning") ~= nil, true)
end

T["saved_usage_reads_only_committed_totals_and_breakdown"] = function()
  require("forge.infra.config").setup({})
  vim.o.columns, vim.o.lines = 150, 110
  local reports = vim.json.decode(table.concat(vim.fn.readfile(
    "nvim/plugins/forge/tests/fixtures/protocol/session-usage-breakdown.json"), "\n"))
  local rpc = require("forge.rpc")
  local mock = mock_client.new()
  mock:respond(rpc.session.usage_tokens_get, mock_client.recording("session-token-spend.json"))
  mock:handle(rpc.session.usage_breakdown_get, function(request) request:reply(reports[request.spec.params.view]) end)
  local requests = mock.requests
  local window = vim.api.nvim_get_current_win()
  local view = { session = { id = "saved", provider = "copilot" } }
  local host = { window_list = { window }, control_win = window, transcript_win = window }
  local tab = vim.api.nvim_get_current_tabpage()
  local panel = require("forge.views.harness.provider_usage").open_saved(view, host, function()
    return vim.api.nvim_get_current_tabpage() == tab
  end)
  MiniTest.finally(function() pcall(panel.close) end)
  local picker_window, picker_buffer = vim.api.nvim_get_current_win(), vim.api.nvim_get_current_buf()
  eq(buffer.find_row(picker_buffer, "Session tokens") ~= nil, true)
  eq(buffer.find_row(picker_buffer, "Overview"), nil)
  keymap.invoke("<Right>", { window = picker_window, buffer = picker_buffer })
  wait_until(function() return buffer.find_row(picker_buffer, "model-a") ~= nil end,
    "Saved model usage was not shown", { context = function() return buffer.text(picker_buffer) end })
  eq(buffer.find_row(picker_buffer, "Credits"), nil)
  eq(vim.tbl_map(function(request)
    return { request.spec.method, request.spec.session_id }
  end, requests), { { "session.usage.tokens.get", "saved" }, { "session.usage.breakdown.get", "saved" } })
  panel.close()
  eq(view.provider_usage_panel, nil)
end

T["usage_ignores_late_reply_after_session_switch"] = function()
  local rpc = require("forge.rpc")
  local mock = mock_client.new()
  mock:defer(rpc.active.provider_usage_get)
  mock:defer(rpc.session.usage_tokens_get)
  local state, panel_win, panel_buf = usage_fixture("codex", 40)
  keymap.invoke("<Right>", { window = panel_win, buffer = panel_buf })
  local overview = mock:take(rpc.active.provider_usage_get)
  local tokens = mock:take(rpc.session.usage_tokens_get)
  local session = require("forge.session")
  local other = session.new_harness_state()
  other.session = { id = "other-session", provider = "copilot" }
  session.select_harness(other)
  eq(vim.api.nvim_win_is_valid(panel_win), false)
  overview:reply({
    source = "queried",
    session_usage = {},
    groups = { { windows = { { label = "Weekly", remaining_fraction = 0.87 } } } },
  })
  tokens:reply({ total = {} })
  eq(vim.api.nvim_win_is_valid(panel_win), false)
end

T["a terminal update supersedes a delayed read from the same session"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:defer(rpc.active.document)
  local updates = {}
  local observer = require("forge.views.harness.terminals").watch({
    session_id = "current",
    alive = function() return true end,
    capability = function() return { background_terminals = true } end,
    update = function(snapshot) updates[#updates + 1] = snapshot end,
    notice = error,
  })
  MiniTest.finally(observer.close)
  local pending = host:take(rpc.active.document)
  eq(pending.spec.params.operation, "background_terminals")
  local current = { supported = true, terminal = { { id = "running" } } }
  host:publish("provider_event", { kind = "terminals_changed", data = current }, "current")
  host:publish("provider_event", { kind = "terminals_changed", data = {} }, "other")
  pending:reply({ supported = true, terminal = {} })
  eq(updates, { current })
end

T["status_view_validates_synchronously_without_a_hidden_native_buffer"] = function()
  local transcript, window, _, composer = require("forge.views.harness.layout").open("thin-status")
  local notices = {}
  local status = require("forge.views.harness.status_view").new({
    transcript = { document = "thin-status", buffer = transcript },
    transcript_window = window, composer_window = composer,
    alive = function() return true end,
    notice = function(message) notices[#notices + 1] = message end,
  })
  MiniTest.finally(function() pcall(status.close, status) end)
  local before = #vim.api.nvim_list_bufs()
  local snapshot = { document = "thin-status:status", revision = 2, block = {
    { id = "status", text = { "Working · 4s" }, metadata = { status = { row = 0, animated = true } } },
  } }
  eq(status:accepts(snapshot), true)
  status:publish(snapshot)
  eq(rawget(status, "native"), nil)
  eq(#vim.api.nvim_list_bufs(), before)
  eq(status:accepts({ document = "thin-status:status", revision = 1, block = {} }), false)
  eq(status:accepts({ document = "other:status", revision = 3, block = {} }), false)
  eq(#notices, 1)
end

T["presentation_sync_skips_status_validation_and_publish_when_status_is_omitted"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:handle(rpc.active.document, function(request)
    local operation = request.spec.params.operation
    if operation == "background_terminals" then request:reply({ supported = false })
    elseif operation ~= "open" and operation ~= "sync" then request:reply({}) end
  end)
  local transcript, window, composer, input = require("forge.views.harness.layout").open("omit-status")
  local owner = require("forge.views.harness.transcript_view").open({
    session_id = "omit-status", transcript_buffer = transcript, transcript_window = window,
    composer_buffer = composer, composer_window = input, is_alive = function() return true end, notice = error,
  }, function(_, failure) assert(not failure, failure) end)
  MiniTest.finally(function() pcall(owner.close) end)
  local open_req = host:take(rpc.active.document)
  open_req:reply({
    transcript = { document = owner.document, revision = 0, block = {
      { id = "body", text = { "hello" }, metadata = { target = {}, decoration = {}, editable_region = {} } },
    } },
    status = { document = owner.document .. ":status", revision = 1, block = {
      { id = "status", text = { "Working" }, metadata = { status = { row = 0, animated = true } } },
    } },
  })
  wait_until(function() return owner.ready end, "transcript did not open")
  local validated, published, rendered = 0, 0, 0
  local orig_render = owner.status_view.render
  stub(owner.status_view, "accepts", function() validated = validated + 1 end)
  stub(owner.status_view, "publish", function() published = published + 1 end)
  stub(owner.status_view, "render", function(view, ...) rendered = rendered + 1 return orig_render(view, ...) end)
  owner.sync()
  host:take(rpc.active.document):reply({
    patch = { {
      document = owner.document, base = 0, next = 1, base_rows = 1, next_rows = 1,
      base_blocks = 1, next_blocks = 1, block_edit = {}, removed_block = {},
      text_edit = { { start_row = 0, removed_rows = 1, text = { "hello world" } } },
      metadata_edit = { { block = "body", row_count = 1, metadata = { target = {}, decoration = {}, editable_region = {} } } },
    } },
  })
  wait_until(function() return not owner.syncing end, "sync with omitted status did not finish")
  eq(buffer.lines(transcript), { "hello world" })
  eq({ validated, published, rendered, owner.status_view.snapshot.revision }, { 0, 0, 0, 1 })
  owner.sync()
  host:take(rpc.active.document):reply({ can_interrupt_steering = true, status = vim.NIL })
  wait_until(function() return not owner.syncing end, "hint-only sync with vim.NIL status did not finish")
  eq({ validated, published, rendered, owner.can_interrupt_steering }, { 0, 0, 1, true })
end

T["status_view_ticks_live_clocks_locally_without_label_timer"] = function()
  local datetime = require("forge.integrations.datetime")
  local current_sec = 10
  local tick
  stub(vim.uv, "now", function() return 0 end)
  stub(datetime, "now_override", function() return current_sec end)
  stub(require("forge.infra.render_loop"), "every", function(_, callback)
    tick = function() callback(0) end
    return function() tick = nil end
  end)
  local transcript, window, _, composer = require("forge.views.harness.layout").open("status-clocks")
  local status = require("forge.views.harness.status_view").new({
    transcript = { document = "status-clocks", buffer = transcript },
    transcript_window = window, composer_window = composer,
    alive = function() return true end, notice = error,
  })
  MiniTest.finally(function() pcall(status.close, status) end)
  eq(rawget(status, "label_timer"), nil)
  eq(status.schedule_refresh, nil)
  local snapshot = { document = "status-clocks:status", revision = 1, block = {
    { id = "status", text = {
      "Working · 1/2 checks finished",
      "└ ⠋ tests · Building",
    }, metadata = {
      status = { row = 0, animated = true, hint = "working" },
      clocks = {
        { row = 0, column = #"Working", started_at_ms = 5000, base_elapsed_ms = 0, prefix = " · ", capture = "ForgeTimelineStatus" },
        { row = 1, column = #"└ ⠋ tests", started_at_ms = 7000, base_elapsed_ms = 0, prefix = " · ", capture = "ForgeStatusHint" },
      },
    } },
  } }
  eq(status:accepts(snapshot), true)
  status:publish(snapshot)
  local function clock_labels()
    local labels = {}
    for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(status.buffer, status.clock_namespace, 0, -1, { details = true })) do
      labels[#labels + 1] = { mark[2], mark[3], mark[4].virt_text[1][1], mark[4].virt_text_pos }
    end
    return labels
  end
  eq(clock_labels(), {
    { 0, #"  Working", " · 5s", "inline" },
    { 1, #"└ ⠋ tests", " · 3s", "inline" },
  })
  current_sec = 75
  tick()
  eq(clock_labels(), {
    { 0, #"  Working", " · 1.1m", "inline" },
    { 1, #"└ ⠋ tests", " · 1.1m", "inline" },
  })
end

return T
