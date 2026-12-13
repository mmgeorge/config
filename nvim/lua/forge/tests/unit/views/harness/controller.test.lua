-- Unit tests for `forge.views.harness.controller` (controller.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

---Capture the picker spec the provider chooser opens and updates, with picker close stubbed out.
local function capture_picker(stub)
  local picker = require("forge.views.picker")
  local captured = {}
  stub(picker, "open", function(spec) captured.spec = spec end)
  stub(picker, "update", function(spec) captured.spec = spec end)
  stub(picker, "is_open", function() return false end)
  stub(picker, "close", function() end)
  return captured
end

T["select_provider_offers_fork_for_a_chat_with_exchanges"] = function()
  dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
  local controller = require("forge.views.harness.controller")
  local client = require("forge.client")
  local session = require("forge.session")
  local harness = require("forge.views.harness")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local state = session.harness
  state.session = { id = "source", provider = "fixture_alpha", workspace = "workspace" }
  state.timeline_tab = vim.api.nvim_get_current_tabpage()
  state.composer_win = vim.api.nvim_get_current_win()
  stub(require("forge.views.harness.controller"), "render", function() end)
  stub(client, "request", function(request, callback)
    eq(request.method, "session.exchange.list")
    callback({ { id = "1" } })
  end)
  local switched
  stub(harness, "switch_provider", function(provider, destination) switched = { provider = provider, destination = destination } end)
  local captured = capture_picker(stub)

  controller.select_provider()
  local function choose(spec, value)
    for _, option in ipairs(spec.page_list[1].option_list) do
      if option.value == value then spec.on_confirm({ option = option }) return end
    end
    error("missing option " .. value)
  end
  choose(captured.spec, "fixture_beta")
  local options = captured.spec.page_list[1].option_list
  eq({ options[1].id, options[1].label, options[2].id, options[3].id },
    { "fork", "Fork to Fixture 2", "new", "resume" })
  choose(captured.spec, "fork")
  eq(switched, { provider = "fixture_beta", destination = { kind = "fork", insert = false } })
end

T["select_provider_opens_while_the_chat_is_busy"] = function()
  dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
  local controller = require("forge.views.harness.controller")
  local session = require("forge.session")
  local harness = require("forge.views.harness")
  local activity = dofile("nvim/lua/forge/tests/support/activity.lua")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local state = session.harness
  state.session = { id = "source", provider = "fixture_alpha", workspace = "workspace" }
  state.timeline_tab = vim.api.nvim_get_current_tabpage()
  state.composer_win = vim.api.nvim_get_current_win()
  stub(require("forge.views.harness.controller"), "render", function() end)
  activity.set_busy(state, true)
  local switched = false
  stub(harness, "switch_provider", function() switched = true end)
  local captured = capture_picker(stub)

  controller.select_provider()
  eq(captured.spec.page_list[1].title, "Select Harness")
  eq(switched, false)
end

T["detach_removes_the_selected_source_path_without_submitting"] = function()
  local controller = require("forge.views.harness.controller")
  local attachment = require("forge.views.harness.attachment")
  local state = require("forge.session").harness
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local requests = mock_client.record()
  state.session = { id = "detach-session" }
  state.composer_buf = buffer.scratch({ "/detach" })
  state.composer_win = vim.api.nvim_get_current_win()
  vim.api.nvim_set_current_buf(state.composer_buf)
  attachment.attach(state.composer_buf, function() end)
  attachment.restore(state.composer_buf, { "C:/first/note.txt", "C:/second/note.txt" })
  local opened
  stub(require("forge.views.picker"), "open", function(spec) opened = spec end)

  controller.submit()
  local option = opened.page_list[1].option_list[2]
  eq({ option.label, option.detail }, { "note.txt", "C:/second/note.txt" })
  opened.on_confirm({ option = option })
  eq(attachment.capture(state.composer_buf), { text = "", attachments = { "C:/first/note.txt" },
    placement = { { label = "[File #1]", offset = 0 } } })
  eq(#requests, 0)
end

T["context_command_opens_the_source_session_without_submitting"] = function()
  local controller = require("forge.views.harness.controller")
  local state = require("forge.session").harness
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  state.session = { id = "context-session" }
  state.composer_buf = buffer.scratch({ "/context" })
  state.composer_win = vim.api.nvim_get_current_win()
  vim.api.nvim_set_current_buf(state.composer_buf)
  local opened = 0
  stub(require("forge.views.harness.context"), "open", function(source, host)
    eq(source == state, true)
    eq(host.composer_win, state.composer_win)
    eq(buffer.lines(state.composer_buf), { "" })
    opened = opened + 1
  end)
  local requests = mock_client.record()
  controller.submit()
  buffer.set(state.composer_buf, { "/context" })
  controller.steer_submit()
  buffer.set(state.composer_buf, { "/context" })
  controller.queue_submit()
  eq(opened, 3)
  eq(requests, {})
end

T["timeline_compact_uses_the_composer_command_and_keeps_the_draft"] = function()
  local controller = require("forge.views.harness.controller")
  local state = require("forge.session").harness
  state.session = { id = "current-session" }
  state.capability = { native_compact = true }
  state.transcript_buf = buffer.scratch()
  state.composer_buf = buffer.scratch({ "Draft to keep" })
  local requests = mock_client.record()
  controller.attach_transcript(state.transcript_buf)
  vim.api.nvim_set_current_buf(state.transcript_buf)
  keymap.invoke("oc")
  eq(buffer.lines(state.composer_buf), { "Draft to keep" })
  eq(require("forge.shared.view_command_set").action(controller.composer_command_set(), "compact"), nil)

  buffer.set(state.composer_buf, { "/compact" })
  controller.submit()
  eq(vim.tbl_map(function(request)
    return { request.spec.session_id, request.spec.method, request.spec.params.action }
  end, requests), {
    { "current-session", "session.active.compact" },
    { "current-session", "session.active.prompt.history.record" },
    { "current-session", "session.active.compact" },
  })
end

T["queued_compaction_keeps_its_fifo_slot_and_can_be_retried_and_removed"] = function()
  local controller = require("forge.views.harness.controller")
  local input = require("forge.views.harness.input_state")
  local state = require("forge.session").harness
  state.session = { id = "compact-queue" }
  state.capability = { native_compact = true }
  state.composer_buf = buffer.scratch({ "/compact" })
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.views.harness.prompt_history"), "record", function() end)
  stub(controller, "refresh_winbar", function() end)
  local requests = mock_client.record()
  input.attach(state, function() end)
  local prompt = { id = "before", revision = 1, text = "Before compaction", intent = "queue", delivery = "queued" }
  requests[1].callback({ revision = 1, control_revision = 4, suspended = true, messages = { prompt } })
  local fence = input.control_fence(state)
  state.input.control_revision = 5
  input.under_fence(state, fence, controller.queue_submit)

  local queued = requests[2].spec
  eq(queued.method, "session.active.input.apply")
  eq(queued.params.control_revision, 4)
  eq(queued.params.action, { kind = "compact", id = queued.params.action.id })
  eq(type(queued.params.action.id), "string")
  eq(buffer.text(state.composer_buf), "")
  local compact = { id = queued.params.action.id, revision = 2, text = "/compact", intent = "queue",
    delivery = "failed", error = "Compaction failed", purpose = { kind = "compact" } }
  requests[2].callback({ revision = 2, snapshot = { revision = 2, messages = { prompt, compact } } })
  eq(vim.tbl_map(function(entry) return entry.id end, state.queue), { prompt.id, compact.id })

  local editor = require("forge.views.harness.queue_editor")
  eq(editor.move(state, "", -1), prompt.text)
  eq(requests[3].spec.params.action.id, prompt.id)
  input.retry(state, state.queue[2])
  eq(requests[4].spec.params.action, { kind = "retry", id = compact.id, revision = 2 })
  input.clear_queue(state)
  eq(requests[6].spec.params.action, { kind = "remove", id = compact.id, revision = 2 })
end

T["slash_validation_precedes_leaving_insert_and_dispatching"] = function()
  local controller = require("forge.views.harness.controller")
  local state = require("forge.session").harness
  state.session = { id = "slash-validation" }
  state.composer_buf = buffer.scratch()
  state.composer_win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(state.composer_win, state.composer_buf)
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local effects = {}
  stub(vim.cmd, "stopinsert", function() effects[#effects + 1] = "leave insert" end)
  stub(controller, "open_session_picker", function() effects[#effects + 1] = "picker" end)
  local requests = mock_client.record()
  notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  for _, rejected in ipairs({ "/goal", "/btw", "/task refresh", "/compact later", "/sessions extra" }) do
    buffer.set(state.composer_buf, { rejected })
    controller.submit()
    eq(buffer.text(state.composer_buf), rejected)
  end
  eq(effects, {})
  eq(requests, {})
  buffer.set(state.composer_buf, { "/sessions" })
  controller.submit()
  eq(effects, { "leave insert", "picker" })

  local completions = require("forge.views.harness.completion.command_source").new()
  local labels
  completions:get_completions({ line = "/", cursor = { 1, 1 } }, function(result)
    labels = vim.tbl_map(function(item) return item.label end, result.items)
  end)
  eq(vim.tbl_contains(labels, "/task refresh"), false)
  eq(vim.tbl_contains(labels, "/plan accept on"), true)
end

T["composer_marker_and_permission_code_follow_committed_access"] = function()
  local session = require("forge.session")
  local controller = require("forge.views.harness.controller")
  local snapshot = require("forge.views.harness.snapshot")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local state = session.new_harness_state()
  state.composer_win = vim.api.nvim_get_current_win()
  state.transcript_win = state.composer_win
  state.command_set = controller.command_set()
  local groups = {}
  stub(require("forge.shared.keymaps"), "apply_view_winbar", function(_, _, _, _, segments)
    groups = {}
    for _, segment in ipairs(segments) do groups[segment.text] = segment.group end
  end)
  local function expect_highlight(group, code)
    controller.with_state(state, controller.refresh_winbar)
    eq(vim.wo[state.composer_win].statuscolumn:match("%%#(.-)#"), group)
    if code then eq(groups[code], group) end
  end
  local function commit(label)
    snapshot.apply(state, {
      session = { id = "write-access", approval_mode = "allow" },
      access_abbreviation = label,
    })
  end
  expect_highlight("ForgeHarnessPrompt")
  commit("rx")
  expect_highlight("ForgeHarnessReadOnlyPrompt", "rxax")
  state.access_preference = { write_access = "workspace" }
  state.configuration_error = "settings rejected"
  expect_highlight("ForgeHarnessReadOnlyPrompt", "rxax")
  commit("rxwx")
  expect_highlight("ForgeHarnessPrompt", "rxwxax")
end

T["explicit_activation_is_local_to_the_editor_and_keeps_the_destination_until_cleared"] = function()
  local session = require("forge.session")
  local controller = require("forge.views.harness.controller")
  local navigation = require("forge.views.harness.session_navigation")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local statusline
  stub(package.loaded, "lualine", { setup = function(options)
    eq(options.options.globalstatus, true)
    statusline = options.sections.lualine_x[1]
  end })
  stub(package.loaded, "noice", { api = { status = { message = { has = function() return false end } } } })
  require("plugins.lualine")[1].config()
  stub(require("forge.client"), "request", function() error("Activation must not contact the host") end)
  local function view(id, workspace)
    local state = session.new_harness_state()
    state.session = { id = id, workspace = workspace, model = "fixture", effort = "high" }
    state.composer_buf = buffer.scratch()
    session.register_harness(id, state)
    return state
  end
  local first = view("first", "workspace-one")
  local second = view("second", "workspace-two")
  local function submit(state, text, action)
    buffer.set(state.composer_buf, { text })
    controller.with_state(state, action or controller.submit)
  end
  eq(statusline(), "")
  first.activity = { revision = 1, phase = "working" }
  submit(first, "/activate")
  eq(buffer.text(first.composer_buf), "")
  eq(session.active_session_id(), "first")
  eq(statusline(), "fixture high")
  local initial_label = statusline()
  submit(first, "/activate")
  eq(statusline(), initial_label)
  session.select_harness(second)
  submit(second, "/activate extra")
  eq(buffer.text(second.composer_buf), "/activate extra")
  eq(session.active_session_id(), "first")
  first.session.name = "100% ready"
  first.session.resolved_model = "resolved"
  first.session.service_tier = "fast"
  controller.with_state(first, controller.refresh_winbar)
  local label = vim.api.nvim_eval_statusline(statusline(), {}).str
  eq(label, "󱐌 resolved high")
  first.session.effort = "low"
  first.session.service_tier = "default"
  controller.with_state(first, controller.refresh_winbar)
  eq(vim.api.nvim_eval_statusline(statusline(), {}).str, "resolved low")

  submit(second, "/activate", controller.steer_submit)
  eq(session.active_session_id(), "second")
  submit(first, "/deactivate", controller.queue_submit)
  eq(statusline(), "")
  submit(second, "/activate")
  local unrelated = view("unrelated", "workspace-one")
  navigation.session_deleted(unrelated.session.id)
  eq(session.active_session_id(), "second")
  navigation.session_deleted("second")
  eq(statusline(), "")
  submit(first, "/activate")
  navigation.history_clear()
  eq(statusline(), "")
end

T["timeline_activation_dispatches_quickfix_and_source_columns"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local actions = require("forge.views.harness.source_actions")
  state.transcript_buf = vim.api.nvim_get_current_buf()
  state.session = { id = "fixture", workspace = "workspace" }
  local action = { kind = "quickfix", title = "Compiler", items = {} }
  state.presentation = {
    activate = function(callback) callback(action, {}) end,
    open_output = function() return false end,
  }
  local received
  actions.quickfix = function(workspace, value) received = { workspace, value } end
  actions.open_file = function(workspace, value) received = { workspace, value } end
  actions.open_link = function(workspace, value) received = { workspace, value } end
  controller.open_timeline_entry()
  eq(received, { "workspace", action })
  action = { kind = "file", path = "file.rs", line = 7, column = 9 }
  controller.open_timeline_entry()
  eq(received, { "workspace", action })
  action = { kind = "url", url = "nested/source.rs#L9" }
  controller.open_timeline_entry()
  eq(received, { "workspace", action.url })
  dofile("nvim/lua/forge/tests/support/stub.lua")(require("forge.views.harness.questions"), "open_saved",
    function(_, questions) received = questions end)
  action = { kind = "historical_questions", question_set_id = "saved-set", questions = { { status = "Answered" } } }
  controller.open_timeline_entry()
  eq(received, action.questions)
end

T["suggestion_action_confirms_with_session_workspace"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  state.transcript_buf = vim.api.nvim_get_current_buf()
  state.session = { id = "fixture", workspace = "workspace" }
  local edit = { path = "lua/cache.lua", first_line = 3, original = { "old" }, start_line = 3, end_line = 3,
    replacement = { "new" } }
  state.presentation = {
    activate = function(callback) callback({ kind = "suggestion", edit = edit }, {}) end,
    open_output = function() return false end,
  }
  local confirmed
  dofile("nvim/lua/forge/tests/support/stub.lua")(require("forge.shared.suggestion"), "confirm_apply",
    function(workspace, applied) confirmed = { workspace, applied } end)
  controller.open_timeline_entry()
  eq(confirmed, { "workspace", edit })
end

T["unavailable_owner_shows_failure_and_preserves_prompt"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local activity = require("forge.views.harness.activity")
  local failures, calls, header = {}, 0, ""
  require("forge.infra.notifications").error = function(message) failures[#failures + 1] = message end
  require("forge.client").request = function() calls = calls + 1 end
  require("forge.shared.keymaps").apply_view_winbar = function(_, _, _, _, segments)
    header = table.concat(vim.tbl_map(function(segment) return segment.text end, segments))
  end
  state.session = { id = "unavailable", provider = "mock", model = "test" }
  state.runtime_epoch = "new-owner"
  state.composer_buf = buffer.scratch()
  state.transcript_win = vim.api.nvim_get_current_win()
  state.command_set = controller.command_set()
  local reason = "Recover terminal requests: no such table: terminal_request"
  assert(activity.receive(state, { revision = 1, phase = "unavailable", unavailable_reason = reason }, "new-owner"))
  buffer.set(state.composer_buf, { "preserve this prompt" })
  controller.refresh_winbar()
  assert(header:find(reason, 1, true), header)
  for _, submit in ipairs({ controller.submit, controller.queue_submit, controller.steer_submit }) do submit() end
  eq(calls, 0)
  eq(buffer.line(state.composer_buf, 1), "preserve this prompt")
  eq(#failures, 3)
  for _, failure in ipairs(failures) do assert(failure:find(reason, 1, true), failure) end
  local opened = false
  require("forge.views.harness").new_session = function() opened = true end
  buffer.set(state.composer_buf, { "/new" })
  controller.submit()
  eq(opened, true)
end

-- The host replaces a failed session owner without restarting, and the replacement holds none of
-- the documents its predecessor opened. The view compared only the session and the host
-- generation, so it kept synchronizing the presentation of the owner that no longer existed.
T["render_reopens_the_presentation_when_the_host_replaces_the_session_owner"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local client = require("forge.client")
  stub(client, "host_get_generation", function() return 1 end)
  stub(require("forge.shared.keymaps"), "apply_view_winbar", function() end)
  local opened = {}
  stub(require("forge.views.harness.presentation"), "open", function(options)
    local presentation = { session_id = options.session_id, host_generation = client.host_get_generation(),
      runtime_epoch = options.runtime_epoch and options.runtime_epoch(), closed = false, sync_count = 0 }
    function presentation.sync() presentation.sync_count = presentation.sync_count + 1 end
    function presentation.close(close_options)
      presentation.closed, presentation.close_options = true, close_options
      return true
    end
    opened[#opened + 1] = presentation
    return presentation
  end)
  state.session = { id = "reopened", provider = "mock", model = "test" }
  state.runtime_epoch = "failed-owner"
  state.transcript_buf, state.composer_buf = buffer.scratch(), buffer.scratch()
  vim.api.nvim_win_set_buf(0, state.transcript_buf)
  state.transcript_win = vim.api.nvim_get_current_win()

  controller.render()
  controller.render()
  eq({ #opened, opened[1].sync_count, opened[1].closed }, { 1, 1, false })

  -- A state read or a resumed session reports the owner that replaced the failed one.
  state.runtime_epoch = "replacement-owner"
  controller.render()
  eq(#opened, 2)
  eq({ opened[1].closed, opened[1].close_options, opened[1].sync_count }, { true, { preserve_buffer = true }, 1 })
  assert(state.presentation == opened[2], "the view kept the presentation of the replaced owner")
  eq(opened[2].runtime_epoch, "replacement-owner")
end

-- A submit while the view's host is being replaced cannot run, and it used to keep the draft
-- without a word, in a live view and in one returning to its own provider alike.
T["submit_during_a_provider_switch_says_why_and_keeps_the_draft"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local notifications = require("forge.infra.notifications")
  local notice_list, calls = {}, 0
  notifications.warn = function(message) notice_list[#notice_list + 1] = message end
  notifications.error = function(message) notice_list[#notice_list + 1] = message end
  require("forge.client").request = function() calls = calls + 1 end
  state.session = { id = "switching", provider = "mock", model = "test" }
  state.composer_buf = buffer.scratch()
  state.switching_provider, state.switch_notice = true, "Switching Harness to Codex CLI"
  buffer.set(state.composer_buf, { "keep this prompt" })
  for _, submit in ipairs({ controller.submit, controller.queue_submit, controller.steer_submit }) do submit() end
  state.host_error = "Harness now serves Codex CLI. Submit or run :ForgeHarness to return to Mock."
  state.diagnostic = { host_error = { text = state.host_error, recovery = "reconnect" } }
  controller.submit()
  eq({ calls, buffer.line(state.composer_buf, 1), #notice_list }, { 0, "keep this prompt", 4 })
  for _, notice in ipairs(notice_list) do
    assert(notice:find("Switching Harness to Codex CLI", 1, true) and notice:find("draft", 1, true), notice)
  end
end

T["harness_child_steering"] = function()
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  require("forge.views.harness.prompt_history").record = function() end
  require("forge.infra.notifications").warn = function() end
  require("forge.infra.notifications").error = function() end
  require("forge.infra.notifications").info = function() end
  controller.refresh_winbar = function() end
  controller.render = function() end
  controller.drain = function() end
  state.session = { id = "child-steering", model = "test" }
  state.composer_buf = buffer.scratch()
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, true)
  state.capability = { native_steer = true }
  state.queue, state.pending_steer = {}, {}
  state.selected_agent_run_id = "child"
  local child = { id = "child", state = "ready", provider_thread_id = "thread" }
  local exchange = {
    agent_id = "child",
    state = "running",
    turn = { { state = "running", provider = { thread_id = "thread", turn_id = "turn" } } },
  }
  state.agent = { run = { child }, exchange = { exchange } }
  -- The host resolves the child's active provider turn and decides whether a message steers it or
  -- waits for its next input boundary, so the editor addresses only the selected child identity.
  local calls, other_calls, reply = {}, {}, nil
  client.request = function(request_specification, callback)
    local method = request_specification.method
    local params = request_specification.params or {}
    if method:match("^session%.active%.agent%.") then
      calls[#calls + 1] = { method = method, params = params, session_id = request_specification.session_id }
      reply = callback
    else
      other_calls[#other_calls + 1] = method
    end
  end
  local function main_agent_requested()
    return vim.iter(other_calls):any(function(method)
      return method == "session.active.prompt.submit" or method == "session.active.input.apply" or method == "session.active.turn.steer"
    end)
  end
  buffer.set(state.composer_buf, { "review the boundary" })
  controller.steer_submit()
  assert(#calls == 1 and calls[1].method == "session.active.agent.message.send")
  assert(calls[1].session_id == "child-steering" and calls[1].params.target == "child")
  eq(calls[1].params.message, "review the boundary")
  -- The composer empties at submission, so a second submit before the reply sends nothing.
  eq(buffer.line(state.composer_buf, 1), "")
  controller.steer_submit()
  controller.submit()
  eq(#calls, 1)
  reply(nil, "turn already completed")
  assert(buffer.line(state.composer_buf, 1) == "review the boundary" and #state.queue == 0, "failed child steering became a new request")
  assert(not main_agent_requested(), "failed child steering fell back to the main agent")
  controller.submit()
  assert(#calls == 2 and calls[2].method == "session.active.agent.followup" and calls[2].params.target == "child")
  eq(buffer.line(state.composer_buf, 1), "")
  reply({ status = "admitted" })
  assert(buffer.line(state.composer_buf, 1) == "" and #state.queue == 0)
  buffer.set(state.composer_buf, { "rejected while typing" })
  controller.steer_submit()
  buffer.set(state.composer_buf, { "newer text" })
  reply(nil, "turn already completed")
  eq(buffer.line(state.composer_buf, 1), "newer text")
  buffer.set(state.composer_buf, { "another steer" })
  controller.steer_submit()
  assert(#calls == 4 and calls[4].params.message == "another steer")
  buffer.set(state.composer_buf, { "new draft while awaiting acknowledgement" })
  reply({ delivery = "steered" })
  assert(buffer.line(state.composer_buf, 1) == "new draft while awaiting acknowledgement", "acknowledgement erased newer input")
  state.selected_agent_run_id = "missing"
  controller.submit()
  assert(#calls == 5 and calls[5].params.target == "missing", "missing child input was not addressed to that child")
  assert(not main_agent_requested(), "missing child input fell back to the main agent")
end

T["new_session_commands_choose_tab_mode"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local calls = {}
  state.session = { id = "source", model = "test" }
  state.ready = true
  state.composer_buf = buffer.scratch()
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
  require("forge.views.harness").new_session = function(_, options)
    calls[#calls + 1] = options.open_mode
  end
  for _, command in ipairs({ "/clear", "/new" }) do
    buffer.set(state.composer_buf, { command })
    controller.submit()
    eq(buffer.line(state.composer_buf, 1), "")
  end
  eq(calls, { "current", "tab" })
end

T["session_picker_command_alias"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local slash = require("forge.views.harness.slash_command")
  state.session = { id = "source", model = "test" }
  state.ready = true
  state.composer_buf = buffer.scratch()
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
  local opened = 0
  controller.open_session_picker = function() opened = opened + 1 end
  for _, command in ipairs({ "/sessions", "/s" }) do
    eq(slash.parse(command).kind, "command")
    eq(slash.parse(command).queues, false)
    buffer.set(state.composer_buf, { command })
    controller.submit()
    eq(buffer.line(state.composer_buf, 1), "")
  end
  eq(opened, 2)
end

T["info_command_opens_session_id_picker"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local slash = require("forge.views.harness.slash_command")
  local picker = require("forge.views.picker")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  state.session = { id = "session-123", model = "test" }
  state.ready = true
  state.composer_buf = buffer.scratch()
  state.composer_win = vim.api.nvim_get_current_win()
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
  local opened
  stub(picker, "open", function(spec) opened = spec end)
  eq(slash.parse("/info").kind, "command")
  eq(slash.parse("/info").queues, false)
  buffer.set(state.composer_buf, { "/info" })
  controller.submit()
  eq(buffer.text(state.composer_buf), "")
  eq(opened.owner, "harness-info")
  eq(opened.page_list[1].read_only, true)
  eq(opened.page_list[1].option_list[1].columns, { "Session ID", "session-123", "l copy" })
  eq(opened.action_list[1].key, "l")
  local clipboard, unnamed, updated
  vim.g.clipboard = {
    name = "Harness info fixture",
    copy = { ["+"] = function(lines) clipboard = lines end, ["*"] = function() end },
    paste = { ["+"] = function() return { {}, "v" } end, ["*"] = function() return { {}, "v" } end },
  }
  opened.action_list[1].callback(nil, { update = function(spec)
    updated = spec
  end })
  eq(clipboard, { "session-123" })
  unnamed = vim.fn.getreg('"')
  eq(unnamed, "session-123")
  eq(updated.page_list[1].option_list[1].columns[3], "copied!")
end

T["config_opens_without_harness_windows"] = function()
  local session = require("forge.session")
  local state = session.harness
  local controller = require("forge.views.harness.controller")
  local defaults, openings = {}, {}
  local window = vim.api.nvim_get_current_win()
  local tab_count, window_count = #vim.api.nvim_list_tabpages(), #vim.api.nvim_list_wins()
  require("forge.client").session_initialize = function() error("configuration created a session") end
  require("forge.views.harness.global_settings").open = function(host)
    defaults[#defaults + 1] = host
  end
  require("forge.views.harness.settings").open = function(owner, host)
    openings[#openings + 1] = { owner = owner, host = host }
  end
  controller.open_config()
  eq(defaults[1].control_win, window)
  eq(#openings, 0)
  state.session = { id = "active-elsewhere" }
  controller.open_config()
  eq(#defaults, 2)
  state.composer_buf = vim.api.nvim_get_current_buf()
  state.composer_win = window
  controller.open_config()
  eq(#openings, 1)
  eq(openings[1].owner, state)
  eq(openings[1].host.window_list, { window })
  eq(openings[1].host.control_win, window)
  eq(#vim.api.nvim_list_tabpages(), tab_count)
  eq(#vim.api.nvim_list_wins(), window_count)
end

T["composer_admission"] = function()
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local attachment = require("forge.views.harness.attachment")
  local input = require("forge.views.harness.input_state")
  local host = dofile("nvim/lua/forge/tests/support/input.lua").new(state)
  local warnings, requests, transitions = {}, {}, {}
  controller.refresh_winbar = function() end
  require("forge.infra.notifications").warn = function(message) warnings[#warnings + 1] = message end
  require("forge.infra.notifications").error = function(message) error(message) end
  client.request = function(request, callback)
    requests[#requests + 1] = request
    assert(request.session_id == "initialized-owner", "request escaped its session owner")
    if request.method == "session.active.prompt.history.record" then callback(nil) return end
    assert(host.request(request.method, request.params or {}, callback), request.method)
  end
  controller.task_transition = function(action)
    transitions[#transitions + 1] = action
  end
  state.composer_buf = buffer.scratch()
  attachment.attach(state.composer_buf, function() end)
  state.ready = false
  state.execution_notice = "retained startup notice"
  state.prompt_history = { { text = "older prompt", attachments = {} } }
  state.prompt_history_index = 1
  state.prompt_history_draft = { text = "retained navigation draft", attachments = {} }
  local selected_attachment = "C:/fixture.txt"

  ---@param text string
  local function compose(text)
    buffer.set(state.composer_buf, { text })
    attachment.restore(state.composer_buf, text == "Review [file]" and { selected_attachment } or {})
  end

  -- Every public submission path must reject before even capturing or clearing the draft.
  for _, owner in ipairs({ false, {}, { id = "" } }) do
    state.session = owner or nil
    for _, submit in ipairs({ controller.submit, controller.queue_submit, controller.steer_submit }) do
      for _, text in ipairs({ "/allow", "Review [file]" }) do
        compose(text)
        local draft = attachment.capture(state.composer_buf)
        local history = vim.deepcopy(state.prompt_history)
        local navigation = vim.deepcopy(state.prompt_history_draft)
        for _ = 1, 2 do submit() end
        assert(vim.deep_equal(attachment.capture(state.composer_buf), draft), "early admission changed the draft")
        assert(vim.deep_equal(state.prompt_history, history), "early admission recorded history")
        assert(state.prompt_history_index == 1 and vim.deep_equal(state.prompt_history_draft, navigation),
          "early admission reset history navigation")
        assert(state.execution_notice == "retained startup notice", "early admission cleared startup state")
        assert(state.input == nil and #requests == 0 and #transitions == 0, "early admission sent session work")
      end
    end
  end
  eq(#warnings, 36)
  for _, warning in ipairs(warnings) do assert(warning == "Harness is still initializing") end

  -- A recorded startup failure replaces the "still initializing" warning with its cause.
  local startup_errors = {}
  local raise = require("forge.infra.notifications").error
  require("forge.infra.notifications").error = function(message) startup_errors[#startup_errors + 1] = message end
  state.session, state.start_failure = nil, "child continuation policy points to an unknown task"
  compose("/allow")
  controller.submit()
  assert(#warnings == 36 and #startup_errors == 1, "startup failure fell back to the initializing warning")
  assert(startup_errors[1]:find("Harness failed to start: child continuation policy", 1, true), startup_errors[1])
  state.start_failure = nil
  require("forge.infra.notifications").error = raise

  -- Ownership, rather than the legacy ready marker, releases the same draft for one explicit submission.
  state.session = { id = "initialized-owner", provider = "mock" }
  state.presentation = {
    capture_prompt = function()
      return { document = "composer", buffer = state.composer_buf, is_current = function() return true end }
    end,
  }
  input.attach(state, function() end)
  assert(#host.requests == 0, "initialization automatically submitted a retained draft")
  compose("/allow")
  controller.submit()
  assert(#transitions == 1 and transitions[1].change.mode == "allow")
  eq(state.prompt_history[1].text, "/allow")

  for _, submit in ipairs({ controller.submit, controller.queue_submit, controller.steer_submit }) do
    compose("Review [file]")
    local history_count, input_count = #state.prompt_history, #host.requests
    submit()
    assert(#state.prompt_history == history_count + 1, "resubmission did not record exactly one history entry")
    assert(#host.requests == input_count + 1, "resubmission did not send exactly one input")
    local message = host.requests[#host.requests].parameters.action.message
    assert(message.text == "Review [file]" and vim.deep_equal(message.attachments, { selected_attachment }))
    assert(attachment.capture(state.composer_buf).text == "", "accepted input did not clear composer")
    host.flush()
    submit()
    assert(#host.requests == input_count + 1 and #state.prompt_history == history_count + 1,
      "empty composer duplicated the accepted input")
  end
  assert(not state.ready, "fixture must exercise valid ownership with the legacy ready marker false")
end

T["continuation_sync"] = function()
  local client = require("forge.client")
  local session = require("forge.session")
  local controller = require("forge.views.harness.controller")
  local question = require("forge.views.harness.plan_question")
  local state = session.harness
  local activity_fixture = dofile("nvim/lua/forge/tests/support/activity.lua")
  local receive, host, continuation, state_reply, submitted
  local goal_requests, snapshot_requests = 0, 0
  local question_requests, question_presentations = nil, 0
  local queued = {}
  local input_revision = 0
  controller.render = function() end
  controller.refresh_winbar = function() end
  question.open = function(elicitation, value)
    question_presentations = question_presentations + 1
    host = value
    host.elicitation = elicitation
  end
  client.session_events_subscribe = function(callback) receive = callback return function() end end
  client.request = function(request_specification, callback)
    local method = request_specification.method
    local params = request_specification.params or {}

    if method == "session.active.question.continue" then continuation = callback
    elseif method == "session.active.state.get" then
      snapshot_requests = snapshot_requests + 1
      state_reply = callback
    elseif method == "session.active.command.apply" and params.action == "continue" then goal_requests = goal_requests + 1
    elseif method == "session.active.prompt.submit" then submitted = params.text
    elseif method == "session.active.prompt.history.record" then callback({})
    elseif method == "session.active.agent.start" then continuation = callback
    elseif method == "session.active.input.get" then
      callback({ revision = input_revision, messages = queued, suspended = false, execution_busy = false })
    elseif method == "session.active.input.apply" then
      assert(params.action.kind == "submit", "unexpected input operation")
      question_requests = function()
        input_revision = input_revision + 1
        callback({ operation_id = params.id, revision = input_revision, suspended = false,
          execution_busy = false, upsert = {}, removed = {} })
      end
    else error("unexpected request: " .. method) end
  end

  local function queue(text)
    queued = { { id = text, text = text, intent = "queue", delivery = "queued", revision = 1 } }
    input_revision = input_revision + 1
    require("forge.views.harness.input_state").refresh(state)
  end

  local function snapshot(goal, elicitation)
    return { session = state.session, goal = goal, active_elicitation = elicitation }
  end

  local function present(owner)
    state.active_elicitation = {
      owner = owner,
      elicitation = {
        question_set = { id = owner, questions = {
          { id = "choice", question = "Continue?", options = {} },
        } },
        answer = {}, current_index = 1,
      },
    }
    controller.present_plan_question(true)
    assert(host, "question host did not open")
    host.continue()
  end

  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win =
    require("forge.views.harness.layout").open("continuation-sync")
  MiniTest.finally(function() pcall(require("forge.views.harness.workspace").release, state) end)
  state.session = { id = "continuation-sync", provider = "mock", model = "mock", approval_mode = "ask" }
  controller.attach()
  vim.api.nvim_set_current_win(state.composer_win)
  local focused_window = vim.api.nvim_get_current_win()
  -- Execution activity comes only from owner publications, never from a pending RPC.
  local owner_activity = vim.deepcopy(state.activity)
  present("plan_acceptance")
  local goal = { state = "active", native = false }
  receive("goal_continue_requested", goal, state.session.id)
  receive("plan_accepted", {}, state.session.id)
  vim.wait(20, function() return false end, 5)
  assert(goal_requests == 0, "goal advanced before the acceptance response")
  assert(vim.deep_equal(state.activity, owner_activity), "continuation request fabricated execution activity")
  continuation({})
  assert(not require("forge.views.harness.activity").busy(state))
  local before_stale_reply = snapshot_requests
  receive("plan_accepted", {}, state.session.id)
  state_reply(snapshot(goal, state.active_elicitation))
  wait_until(function() return snapshot_requests > before_stale_reply end,
    "coalesced invalidation did not request a fresh snapshot")
  assert(goal_requests == 0, "goal advanced using the consumed acceptance snapshot")
  state_reply(snapshot(goal))
  if state.state_sync_pending then state_reply(snapshot(goal)) end
  assert(goal_requests == 0 and not require("forge.views.harness.activity").busy(state), "snapshot dispatched a duplicate host-owned continuation")
  assert(vim.api.nvim_get_current_win() == focused_window, "continuation changed keyboard focus")

  activity_fixture.set_busy(state, false)
  state.goal = nil
  queue("queued after clarification")
  present("interaction")
  receive("question_answered", {}, state.session.id)
  continuation({})
  receive("question_answered", {}, state.session.id)
  local before_question_reply = snapshot_requests
  state_reply(snapshot(nil, state.active_elicitation))
  wait_until(function() return snapshot_requests > before_question_reply end,
    "answered clarification did not request a fresh snapshot")
  assert(submitted == nil, "queue drained using an outdated clarification snapshot")
  state_reply(snapshot())
  if state.state_sync_pending then state_reply(snapshot()) end
  assert(submitted == nil and state.queue[1].text == "queued after clarification",
    "clarification completion duplicated or lost host-owned input")
  assert(goal_requests == 0, "snapshot completion duplicated goal continuation")
  activity_fixture.set_busy(state, false)
  submitted = nil
  state.capability.agent = { catalog = true }
  local followed = false
  state.presentation = { follow_tail = function() followed = true end }
  controller.spawn_agent("explorer", "Inspect tests")
  assert(followed, "spawn did not resume tail following")
  state.presentation = nil
  queue("queued after child")
  state.cancel_requested = true
  continuation({})
  assert(submitted == nil, "spawn drained input before its fresh snapshot")
  state_reply(snapshot())
  if state.state_sync_pending then state_reply(snapshot()) end
  assert(submitted == nil and state.queue[1].text == "queued after child",
    "spawn completion duplicated or lost host-owned input")

  queued = {}
  input_revision = input_revision + 1
  require("forge.views.harness.input_state").refresh(state)
  activity_fixture.set_busy(state, false)
  state.queue, state.goal = {}, nil
  for _, owner in ipairs({ "plan", "interaction" }) do
    for _, outcome in ipairs({ "retained", "replaced", "withdrawn" }) do
      state.plan_question_open = false
      state.active_elicitation = {
        owner = owner, plan_id = owner == "plan" and "plan" or nil,
        exchange_id = owner == "interaction" and "exchange" or nil,
        elicitation = { revision = 1, current_index = 1,
          answer = { { question_id = "first", response = { kind = "selected", option = "Rust" } } },
          question_set = { id = "set", questions = {
            { id = "first", question = "Language?", options = {} },
            { id = "second", question = "Scope?", options = {} },
          } },
        },
      }
      controller.present_plan_question(true)
      local count = question_presentations
      host.ask({ question_id = "second", text = "What do you mean?" })
      controller.present_plan_question(true)
      assert(question_presentations == count and #state.pending_submit == 1, "picker reopened during explanation")
      local pending = vim.deepcopy(state.active_elicitation)
      if outcome == "replaced" then pending.elicitation.revision = 2 end
      if outcome == "withdrawn" then pending = nil end
      question_requests({})
      controller.present_plan_question(true)
      assert(question_presentations == count, "picker reopened before authoritative synchronization")
      state_reply(snapshot(nil, pending))
      vim.wait(30, function() return false end, 5)
      if pending then
        assert(question_presentations == count + 1, "pending question did not reopen after explanation")
        assert(vim.deep_equal(host.elicitation, pending.elicitation), "reopening lost answers or replacement")
        host.closed()
        assert(not state.plan_question_open)
        controller.present_plan_question(false)
        assert(question_presentations == count + 1, "dismissed question reopened without user action")
        controller.reopen_question()
        assert(question_presentations == count + 2, "reopen command did not restore pending question")
      else
        assert(question_presentations == count, "withdrawn question reopened")
      end
    end
  end
end

-- Owner activity reads `working` while any command is being applied, so a review that only
-- applied an interrupt, an acceptance, or another command flashed `plan · draft`. Only a planning
-- turn that is still running, which the session phase reports, keeps a submitted plan in draft.
T["plan_review_label_follows_a_running_turn_rather_than_owner_activity"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local header = ""
  require("forge.shared.keymaps").apply_view_winbar = function(_, _, _, _, segments)
    header = table.concat(vim.tbl_map(function(segment) return segment.text end, segments))
  end
  state.command_set = controller.command_set()
  state.transcript_win = vim.api.nvim_get_current_win()
  state.host_error, state.sync_error, state.connection_error = nil, nil, nil
  state.session = { id = "plan-label", provider = "fixture_alpha", model = "test", resolved_model = "test",
    active_task = { kind = "plan", phase = "review", status = "waiting" } }
  state.runtime_epoch = "epoch"
  state.activity = { revision = 1, phase = "working" }
  state.status = { kind = "awaiting_plan_review", plan_id = "plan", revision = 1 }
  controller.refresh_winbar()
  assert(header:find("plan · review", 1, true), header)
  state.status = { kind = "working", activity = "planning", duration_ms = 0 }
  controller.refresh_winbar()
  assert(header:find("plan · draft", 1, true), header)
  state.activity = { revision = 2, phase = "idle" }
  state.status = { kind = "awaiting_plan_review", plan_id = "plan", revision = 1 }
  controller.refresh_winbar()
  assert(header:find("plan · review", 1, true), header)
end

-- A compaction while a plan waits in review holds no planning turn, so the winbar keeps
-- `plan · review` for the whole compaction instead of reading `plan · draft` until it ends. A
-- compaction that stopped a planning turn still reads as that turn's draft.
T["plan_review_label_holds_through_a_compaction_between_turns"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local header = ""
  require("forge.shared.keymaps").apply_view_winbar = function(_, _, _, _, segments)
    header = table.concat(vim.tbl_map(function(segment) return segment.text end, segments))
  end
  state.command_set = controller.command_set()
  state.transcript_win = vim.api.nvim_get_current_win()
  state.host_error, state.sync_error, state.connection_error = nil, nil, nil
  state.session = { id = "plan-compaction", provider = "fixture_alpha", model = "test", resolved_model = "test",
    active_task = { kind = "plan", phase = "review", status = "waiting" } }
  state.runtime_epoch = "epoch"
  state.activity = { revision = 1, phase = "working" }
  state.status = { kind = "compacting", started_at_ms = 0, turn_waiting = false }
  controller.refresh_winbar()
  assert(header:find("plan · review", 1, true), header)
  state.status = { kind = "compacting", started_at_ms = 0, turn_waiting = true }
  controller.refresh_winbar()
  assert(header:find("plan · draft", 1, true), header)
end

-- An acceptance made while the task is paused is only recorded. When it raised execution
-- questions, the review's decision reply cannot say so, because the questions come first; the
-- answer that settles the last of them reports how to carry the acceptance out, once.
T["last_acceptance_answer_on_a_paused_task_reports_the_recorded_acceptance"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local recorded = "Plan acceptance recorded. The task is paused; run /task resume to execute."
  controller.render, controller.refresh_winbar = function() end, function() end
  local host
  local plan_question = require("forge.views.harness.plan_question")
  local original_open = plan_question.open
  plan_question.open = function(_, options) host = options end
  MiniTest.finally(function() plan_question.open = original_open end)
  mock_client.respond({
    ["session.active.question.answer"] = { active_plan = { id = "plan" } },
  })
  local notices = notify.capture({ min_level = vim.log.levels.INFO, notifications = true })
  local function answer_last(task_status)
    host = nil
    state.session = { id = "acceptance-" .. task_status, model = "test",
      active_task = { kind = "plan", phase = "review", status = task_status } }
    state.host_error, state.plan_question_open, state.question_clarification = nil, false, nil
    state.status, state.activity = { kind = "awaiting_input" }, nil
    state.transcript_win = vim.api.nvim_get_current_win()
    state.active_elicitation = { owner = "plan_review", plan_id = "plan", elicitation = {
      revision = 1, question_set = { id = "execution-" .. task_status, questions = { { id = "model" } } } } }
    controller.present_plan_question(true)
    assert(host, "the plan question did not open")
    local settled = 0
    host.answer({ question_id = "model", response = { kind = "selected", option = "default" } },
      function() settled = settled + 1 end)
    eq(settled, 1)
  end
  answer_last("paused")
  eq(notices:messages(), { recorded })
  notices:clear()
  answer_last("running")
  eq(notices:messages(), {})
end

local function effort_scene()
  local scene = { transition = {}, jumps = {}, timers = {} }
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local keymaps = require("forge.shared.keymaps")
  scene.state, scene.controller = state, controller
  mock_client.respond({
    ["provider.model.jumplist.get"] = function(_, callback) callback(scene.jumps) end,
    ["session.active.state.get"] = function(_, callback)
      callback({ session = state.session, capability = state.capability })
    end,
    ["session.active.configure"] = function(request_specification, callback)
      scene.transition[#scene.transition + 1] = { params = request_specification.params or {}, callback = callback }
    end,
  })
  scene.errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  require("forge.shared.keymaps").apply_view_winbar = function(_, _, _, _, segments)
    scene.header_segments = segments
    scene.header = table.concat(vim.tbl_map(function(segment) return segment.text end, segments))
  end
  controller.render, controller.attach_transcript = function() controller.refresh_winbar() end, function() end
  state.command_set = controller.command_set()
  state.transcript_win = vim.api.nvim_get_current_win()
  state.session = { id = "effort-test", provider = "fixture_alpha", model = "test", resolved_model = "test", effort = "medium" }
  state.capability = { effort_selection = true, fast_mode = true, ultrafast_mode = true }
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
  state.model_provider, state.model_list = "fixture_alpha", { { id = "test", reasoning = { "minimal", "low", "medium", "high" }, service_tiers = { "fast", "ultrafast" } } }
  function scene.acknowledge(index)
    local request = scene.transition[index]
    state.session = vim.tbl_extend("force", state.session, request.params)
    request.callback({})
  end
  local composer = buffer.scratch()
  keymaps.setup_view_keymaps(composer, "harness", state.command_set)
  function scene.press_effort(command_id, mode)
    local key = keymaps.view_keys_for("harness", command_id)[1]
    local mapping = keymap.get(key, { buffer = composer, mode = mode })
    assert(mapping.buffer == 1 and type(mapping.callback) == "function",
      command_id .. " must be mapped in " .. mode .. " mode")
    keymap.invoke(key, { buffer = composer, mode = mode })
  end
  local original_defer = vim.defer_fn
  dofile("nvim/lua/forge/tests/support/stub.lua")(vim, "defer_fn", function(callback, delay)
    if delay ~= 400 then return original_defer(callback, delay) end
    scene.timers[#scene.timers + 1] = callback
  end)
  return scene
end

T["winbar_distinguishes_fast_and_ultrafast_service_tiers"] = function()
  local scene = effort_scene()
  for _, tier in ipairs({ "default", "fast", "ultrafast" }) do
    scene.state.session.service_tier = tier
    scene.controller.refresh_winbar()
    local marker = ({ fast = "󱐌", ultrafast = "󱐋" })[tier]
    assert(scene.header:find((marker and marker .. " " or "") .. "test medium", 1, true), scene.header)
    for _, segment in ipairs(scene.header_segments) do
      if segment.text == marker then
        eq(segment.group, (tier == "ultrafast" and "ForgeHarnessUltrafast" or "ForgeStatusLabel"))
      end
    end
    assert(not scene.header:find("+", 1, true), "legacy speed marker remains")
    eq((scene.header:find("󱐌", 1, true) ~= nil), (tier == "fast"))
    eq((scene.header:find("󱐋", 1, true) ~= nil), (tier == "ultrafast"))
    assert(not scene.header:find("unverified", 1, true) and not scene.header:find("unsupported", 1, true), scene.header)
  end
end

T["effort_keys_preview_then_send_in_insert_and_normal_modes"] = function()
  local scene = effort_scene()
  for _, mode in ipairs({ "i", "n" }) do
    scene.press_effort("effort_up", mode)
    eq(#scene.transition, 0)
    assert(scene.header:find("test high*", 1, true), scene.header)
    scene.timers[#scene.timers]()
    assert(#scene.transition == 1 and scene.transition[1].params.effort == "high", vim.inspect(scene.transition))
    scene.acknowledge(1)
    scene.press_effort("effort_down", mode)
    scene.timers[#scene.timers]()
    assert(#scene.transition == 2 and scene.transition[2].params.effort == "medium", vim.inspect(scene.transition))
    scene.acknowledge(2)
    scene.transition = {}
  end
end

T["superseded_effort_timer_never_sends_its_intermediate_choice"] = function()
  local scene = effort_scene()
  scene.state.session.effort = "high"
  scene.press_effort("effort_down", "n")
  local superseded = scene.timers[#scene.timers]
  scene.press_effort("effort_down", "n")
  assert(scene.header:find("test low*", 1, true), scene.header)
  superseded()
  eq(#scene.transition, 0)
  scene.timers[#scene.timers]()
  assert(#scene.transition == 1 and scene.transition[1].params.effort == "low")
  assert(scene.header:find("test low", 1, true) and not scene.header:find("*", 1, true), "idle effort change: " .. scene.header)
  scene.acknowledge(1)
  scene.controller.refresh_winbar()
  assert(scene.header:find("test low", 1, true) and not scene.header:find("*", 1, true), scene.header)
end

local function jumplist_scene()
  local scene = effort_scene()
  scene.jumps = vim.json.decode(table.concat(vim.fn.readfile("nvim/lua/forge/tests/fixtures/protocol/model-jumplist.json"), "\n"))
  scene.state.model_list = { { id = "sol", reasoning = { "low", "medium", "high", "xhigh" }, default_reasoning = "medium" },
    { id = "astra", reasoning = { "high", "xhigh" }, default_reasoning = "high", service_tiers = { "fast" },
      default_context_window = "small", context_window = { { id = "small" }, { id = "large" } } } }
  scene.state.session.model, scene.state.session.resolved_model, scene.state.session.effort = "default", "sol", "default"
  return scene
end

T["returning_to_the_resolved_default_effort_sends_no_change"] = function()
  local scene = jumplist_scene()
  scene.press_effort("effort_up", "n")
  assert(scene.header:find("sol high*", 1, true), scene.header)
  scene.press_effort("effort_down", "n")
  scene.timers[#scene.timers]()
  eq(#scene.transition, 0)
end

T["jumplist_stops_at_each_end_and_sends_the_entire_model_choice"] = function()
  local scene = jumplist_scene()
  scene.press_effort("effort_up", "n")
  scene.press_effort("effort_up", "n")
  scene.press_effort("effort_down", "n")
  assert(scene.header:find("sol low*", 1, true), scene.header)
  local first_timer = #scene.timers
  scene.press_effort("effort_down", "n")
  eq(#scene.timers, first_timer)
  scene.press_effort("effort_up", "n")
  scene.press_effort("effort_up", "n")
  assert(scene.header:find("astra high*", 1, true), scene.header)
  local last_timer = #scene.timers
  scene.press_effort("effort_up", "n")
  eq(#scene.timers, last_timer)
  scene.timers[#scene.timers]()
  eq(scene.transition[1].params, { model = "astra", effort = "high", service_tier = "fast", context_window = "large" })
  scene.acknowledge(1)
end

T["jumplist_respects_service_tier_and_context_when_matching_the_current_model"] = function()
  local scene = jumplist_scene()
  local session = scene.state.session
  session.model, session.resolved_model, session.effort = "astra", "astra", "high"
  session.context_window = "large"
  scene.state.session.service_tier = "default"
  scene.press_effort("effort_up", "n")
  scene.timers[#scene.timers]()
  eq(scene.transition[1].params, { effort = "xhigh" })
  scene.acknowledge(1)
  scene.state.session.effort = "high"
  table.insert(scene.jumps, { model = "astra", effort = "high", service_tier = "default" })
  scene.transition = {}
  scene.press_effort("effort_down", "n")
  scene.timers[#scene.timers]()
  eq(scene.transition[1].params, { effort = "high", service_tier = "fast" })
  scene.acknowledge(1)
  table.insert(scene.jumps, 4, { model = "astra", effort = "high", service_tier = "fast", context_window = "small" })
  scene.transition = {}
  scene.press_effort("effort_up", "n")
  scene.press_effort("effort_down", "n")
  scene.timers[#scene.timers]()
  eq(#scene.transition, 0)
  scene.press_effort("effort_up", "n")
  scene.timers[#scene.timers]()
  eq(scene.transition[1].params, { effort = "high", context_window = "small" })
  scene.acknowledge(1)
end

T["toggling_the_active_service_tier_restores_default"] = function()
  local scene = effort_scene()
  scene.state.session.service_tier = "default"
  scene.state.session.model, scene.state.session.resolved_model, scene.state.session.effort = "test", "test", "low"
  scene.controller.toggle_service_tier("fast")
  assert(#scene.transition == 1 and scene.transition[1].params.service_tier == "fast", vim.inspect(scene.transition))
  scene.acknowledge(1)
  scene.controller.refresh_winbar()
  assert(scene.header:find("󱐌 test low", 1, true), scene.header)
  scene.controller.toggle_service_tier("fast")
  assert(#scene.transition == 2 and scene.transition[2].params.service_tier == "default", "toggling the active tier must restore default")
  scene.acknowledge(2)
end

T["unsupported_provider_tier_never_reaches_the_host"] = function()
  local scene = effort_scene()
  scene.state.capability.ultrafast_mode = false
  scene.controller.toggle_service_tier("ultrafast")
  assert(scene.state.configuration_error:find("does not support ultrafast", 1, true))
  eq(#scene.transition, 0)
  scene.errors:assert_none()
end

T["rejected_configuration_preserves_applied_effort"] = function()
  local scene = effort_scene()
  scene.state.session.effort = "low"
  local applied
  scene.controller.configure({ effort = "unavailable" }, function(value) applied = value end)
  scene.transition[#scene.transition].callback(nil, "reasoning effort unavailable")
  assert(applied == false and scene.state.session.effort == "low", "failed configuration replaced the applied setting")
  eq(scene.errors:messages(), { "Configuration rejected: reasoning effort unavailable" })
end

T["unsupported_model_tier_is_rejected_but_an_existing_selection_stays_visible"] = function()
  local scene = effort_scene()
  scene.state.session.effort = "low"
  scene.state.model_list = { { id = "test", service_tiers = { "fast" } } }
  scene.state.session.service_tier = "default"
  local before_invalid = #scene.transition
  scene.controller.configure_service_tier("ultrafast")
  assert(#scene.transition == before_invalid and scene.state.session.service_tier == "default")
  assert(scene.errors[#scene.errors].message:find("does not support ultrafast", 1, true))
  scene.state.session.service_tier = "ultrafast"
  scene.controller.refresh_winbar()
  assert(scene.header:find("󱐋 test low", 1, true) and not scene.header:find("unsupported ultrafast", 1, true), scene.header)
end

-- A task command empties the composer on submission rather than on the host's reply, which can
-- arrive only after a provider turn starts, and a rejection restores the draft unless newer
-- composer work replaced it.
T["task_command_clears_composer_before_reply"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  require("forge.views.harness.prompt_history").record = function() end
  controller.render, controller.refresh_winbar = function() end, function() end
  state.session = { id = "task-composer", model = "test" }
  state.host_error, state.execution_notice = nil, nil
  state.queue, state.pending_steer, state.capability = {}, {}, {}
  state.composer_buf = buffer.scratch()
  local failures = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local requests = mock_client.record()

  buffer.set(state.composer_buf, { "/goal Finish the port" })
  controller.submit()
  local accepted = requests[#requests]
  eq(accepted.spec.method, "session.active.goal.set")
  eq(buffer.text(state.composer_buf), "")
  accepted.callback({ state = "accepted" })
  eq(buffer.text(state.composer_buf), "")

  buffer.set(state.composer_buf, { "/plan Port the renderer" })
  controller.submit()
  local rejected = requests[#requests]
  eq(buffer.text(state.composer_buf), "")
  rejected.callback(nil, "task is already active", { code = "conflict" })
  eq(buffer.text(state.composer_buf), "/plan Port the renderer")
  eq(#failures, 1)

  controller.submit()
  local superseded = requests[#requests]
  buffer.set(state.composer_buf, { "newer draft" })
  superseded.callback(nil, "task is already active", { code = "conflict" })
  eq(buffer.text(state.composer_buf), "newer draft")
end

T["task_slash_commands_deliver_typed_payloads_and_restore_authored_text"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local attachment = require("forge.views.harness.attachment")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.views.harness.prompt_history"), "record", function() end)
  stub(controller, "render", function() end)
  state.session = { id = "typed-task" }
  state.composer_buf = buffer.scratch()
  attachment.attach(state.composer_buf, function() end)
  local requests = mock_client.record()
  notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })

  local path = "C:/task-notes.txt"
  for _, start in ipairs({
    { "/plan   Review this\nKeep its details", "session.active.command.apply", "plan", "Review this\nKeep its details" },
    { "/goal Finish this", "session.active.goal.set", nil, "Finish this" },
  }) do
    buffer.set(state.composer_buf, start[1])
    attachment.restore(state.composer_buf, { path })
    controller.submit()
    local request = requests[#requests]
    eq(request.spec.method, start[2])
    eq(request.spec.params.action, start[3])
    eq(request.spec.params.text, start[4])
    eq(request.spec.params.attachments, { path })
    request.callback({ state = "accepted" })
  end

  local authored = "  /goal   resume  Review the existing work  "
  buffer.set(state.composer_buf, authored)
  attachment.restore(state.composer_buf, { path })
  local draft = attachment.capture(state.composer_buf)
  controller.queue_submit()
  local resume = requests[3]
  eq(resume.spec.method, "session.active.goal.resume")
  eq(resume.spec.params, { message = "Review the existing work", operation_id = resume.spec.params.operation_id })
  resume.callback(nil, "The task is already active")
  eq(attachment.capture(state.composer_buf), draft)
end

-- A task change that committed before its dispatch failed already consumed the submission, so
-- the composer stays empty and the failure stays visible instead of offering the text again.
T["committed_task_change_keeps_the_composer_empty_after_dispatch_failure"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  require("forge.views.harness.prompt_history").record = function() end
  controller.render, controller.refresh_winbar = function() end, function() end
  state.session = { id = "task-committed", model = "test" }
  state.host_error, state.execution_notice = nil, nil
  state.queue, state.pending_steer, state.capability = {}, {}, {}
  state.composer_buf = buffer.scratch()
  local failures = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local requests = mock_client.record()
  buffer.set(state.composer_buf, { "/plan Port the renderer" })
  controller.submit()
  local committed = requests[#requests]
  eq(committed.spec.method, "session.active.command.apply")
  committed.callback(nil, "the task changed but its work could not be dispatched",
    { code = "task_change_committed_dispatch_failed" })
  eq(buffer.text(state.composer_buf), "")
  eq(#failures, 1)
  eq(require("forge.views.harness.diagnostic").get(state, "execution_notice", "error").text,
    "the task changed but its work could not be dispatched")
end

---Place the root view on a turn waiting for one pending question.
local function awaiting_question_scene(session_id)
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  require("forge.views.harness.prompt_history").record = function() end
  controller.render, controller.refresh_winbar = function() end, function() end
  state.session = { id = session_id, model = "test" }
  state.host_error, state.execution_notice, state.selected_agent_run_id = nil, nil, nil
  state.queue, state.pending_steer, state.capability = {}, {}, {}
  state.status = { kind = "awaiting_input" }
  state.questions = { revision = 1, questions = { {
    id = "layout", requirement = "required", resolution = { kind = "pending" }, discussion = {},
    content = { revision = 3, header = "Layout", question = "Which layout?", options = {} },
  } } }
  state.composer_buf = buffer.scratch()
  return state, controller
end

-- The model waits inside its question tool, so a message sent from the composer as a steer sat
-- unread until the question was answered, and Ctrl-I then stopped the turn mid-repair. The
-- composer's message now answers the pending question, which returns the tool at once.
T["composer_message_answers_the_question_a_turn_waits_on"] = function()
  local state, controller = awaiting_question_scene("composer-answer")
  local requests = mock_client.record()
  buffer.set(state.composer_buf, { "Use the split layout" })
  controller.submit()
  eq(#requests, 1)
  eq(requests[1].spec.method, "session.active.question.answer_batch")
  local answers = requests[1].spec.params.answers
  eq(#answers, 1)
  eq({ answers[1].question_id, answers[1].revision, answers[1].action },
    { "layout", 3, { kind = "answer", answer = { kind = "other", text = "Use the split layout" } } })
  eq(buffer.text(state.composer_buf), "")
end

T["refused_composer_answer_returns_the_draft"] = function()
  local state, controller = awaiting_question_scene("composer-answer-refused")
  local requests = mock_client.record()
  notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  buffer.set(state.composer_buf, { "Use the split layout" })
  controller.submit()
  requests[1].callback(nil, "the question changed")
  eq(buffer.text(state.composer_buf), "Use the split layout")
end

-- An optional question left over from finished work is answered in its picker; a prompt starts
-- new work rather than answering it.
T["composer_prompt_without_a_waiting_turn_does_not_answer_questions"] = function()
  local state, controller = awaiting_question_scene("composer-answer-idle")
  state.status = { kind = "idle" }
  local requests = mock_client.record()
  buffer.set(state.composer_buf, { "Start something new" })
  controller.submit()
  for _, request in ipairs(requests) do
    assert(request.spec.method ~= "session.active.question.answer_batch",
      "an idle prompt answered a leftover question")
  end
end

-- Enter submits the composer rather than accepting a completion, so every submission closes the
-- menu; a rejected bare `/read` kept its text and left the menu open with `/read full` ghost text.
T["rejected_command_closes_the_completion_menu"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  controller.render, controller.refresh_winbar = function() end, function() end
  state.session = { id = "rejected-command", model = "test" }
  state.host_error, state.execution_notice = nil, nil
  state.queue, state.pending_steer, state.capability = {}, {}, {}
  state.composer_buf = buffer.scratch()
  vim.api.nvim_win_set_buf(0, state.composer_buf)
  local failures = notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  mock_client.record()
  local hidden = 0
  package.loaded["blink.cmp"] = { hide = function() hidden = hidden + 1 end }
  MiniTest.finally(function() package.loaded["blink.cmp"] = nil end)
  buffer.set(state.composer_buf, { "/read" })
  controller.submit()
  eq(#failures, 1)
  eq(buffer.text(state.composer_buf), "/read")
  eq(hidden, 1)
end

-- A submit the view refuses before reading the draft, because its session is still starting, its
-- provider is switching, or its host now serves another provider, left the completion menu drawn
-- over the transcript until the composer was cleared. Every refusal, submitted or queued, closes it.
T["refused_submit_closes_the_completion_menu"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  controller.render, controller.refresh_winbar = function() end, function() end
  require("forge.views.harness").reconnect = function() return true end
  state.composer_buf = buffer.scratch()
  vim.api.nvim_win_set_buf(0, state.composer_buf)
  notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  mock_client.record()
  local hidden = 0
  package.loaded["blink.cmp"] = { hide = function() hidden = hidden + 1 end }
  MiniTest.finally(function() package.loaded["blink.cmp"] = nil end)
  local refusal_list = {
    { session = nil },
    { session = { id = "switching", model = "test" }, switching_provider = true },
    { session = { id = "detached", model = "test" }, host_error = "Harness now serves Codex CLI." },
  }
  for _, refusal in ipairs(refusal_list) do
    for _, action in ipairs({ controller.submit, controller.queue_submit }) do
      state.session, state.switching_provider, state.host_error = refusal.session, refusal.switching_provider, refusal.host_error
      buffer.set(state.composer_buf, { "/sessions" })
      hidden = 0
      action()
      eq({ buffer.text(state.composer_buf), hidden }, { "/sessions", 1 })
    end
  end
end

T["mode_restart"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local snapshot = require("forge.views.harness.snapshot")
  local activity = require("forge.views.harness.activity")
  local activity_fixture = dofile("nvim/lua/forge/tests/support/activity.lua")
  local requests, failures
  controller.render, controller.refresh_winbar, controller.attach_transcript = function() end, function() end, function() end
  vim.defer_fn = function() end
  local function reset()
    if state.working_timer then state.working_timer:stop() state.working_timer:close() end
    state.working_timer, state.working_started_ns = nil, nil
    state.session = { id = "permission-transition", approval_mode = "ask", active_task = { revision = "task", kind = "goal", phase = "work", status = "running", goal = { objective = "Fixture goal", state = "active" } } }

    state.runtime_epoch, state.snapshot_revision = "permission-owner", 1
    state.activity, state.no_checkpoint = nil, false
    activity_fixture.set_busy(state, true)
    state.execution_notice, state.host_error = nil, nil
    state.cancel_requested = false
    state.stop_request_id, state.cleanup_notice = nil, nil
    state.sync_error, state.connection_error = nil, nil
    state.state_sync_pending, state.state_sync_again, state.state_sync_callback = nil, nil, nil
    state.queue, state.pending_steer, state.capability = {}, {}, {}
    state.approval, state.active_elicitation, state.selected_agent_run_id = {}, nil, nil
    state.status = nil
    state.configuring, state.configuration_debounce, state.pending_config = nil, nil, nil
    requests = mock_client.record()
    failures = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  end
  local function configured(revision, mode)
    local committed = vim.deepcopy(state.session)
    committed.approval_mode = mode
    return snapshot.apply(state, { session = committed, runtime_epoch = state.runtime_epoch,
      snapshot_revision = revision, activity = { revision = revision, phase = "working" } })
  end
  local function last(method)
    local request = requests[#requests]
    assert(request and request.spec.method == method, vim.inspect(request and request.spec))
    return request
  end
  for _, acknowledged_first in ipairs({ true, false }) do
    reset()
    controller.task_transition({ action = "permission", change = { kind = "enable_yolo" } })
    local change = last("session.active.command.apply")
    assert(change.spec.params.action == "permission" and change.spec.params.change.kind == "enable_yolo" and not change.spec.params.target)
    if acknowledged_first then change.callback({ state = "accepted", revision = 1 }) end
    assert(configured(2, "yolo"))
    if not acknowledged_first then change.callback({ state = "accepted", revision = 1 }) end
    assert(activity.busy(state) and state.session.approval_mode == "yolo",
      "configuration acknowledgement regressed the active exchange or committed settings")
    controller.cancel_turn()
    local cancellation = last("session.active.turn.cancel")
    assert(cancellation.spec.params.restore_prompt_if_no_output)
    controller.cancel_turn()
    local latest_cancellation = last("session.active.turn.cancel")
    eq(latest_cancellation, cancellation)
    cancellation.callback({ cancel_requested = true })
    assert(not state.stop_request_id and activity.busy(state), "cancellation reply manufactured idle activity")
    assert(activity.receive(state, { revision = 3, phase = "idle" }, state.runtime_epoch))
    assert(not activity.busy(state) and #requests == 2 and #failures == 0)
  end
  reset()
  local input_state = require("forge.views.harness.input_state")
  input_state.attach(state, function() end)
  last("session.active.input.get").callback({ revision = 10, control_revision = 4, suspended = false, messages = {} })
  requests = mock_client.record()
  controller.cancel_turn()
  local first_cancel = last("session.active.turn.cancel")
  assert(state.input.control_revision == 4 and not state.input.suspended,
    "cancellation predicted authoritative input state")
  input_state.submit(state, "immediate follow-up", {}, "auto")
  local first_submit = last("session.active.input.apply")
  assert(first_submit.spec.params.after_control == first_cancel.spec.params.operation_id and first_submit.spec.params.control_revision == 4,
    "immediate submit omitted its pending cancellation or predicted a control revision")
  controller.cancel_turn()
  eq(#requests, 2)
  first_cancel.callback({ cancel_requested = true })
  input_state.submit(state, "latest follow-up", {}, "auto")
  local second_submit = last("session.active.input.apply")
  assert(second_submit.spec.params.after_control == first_cancel.spec.params.operation_id
    and second_submit.spec.params.control_revision == 4, "submit lost its cancellation correlation")
  assert(#requests == 3 and #failures == 0, "cancellation submission introduced polling or errors")
  state.input = nil
  reset()
  controller.task_transition({ action = "permission", change = { kind = "set_approval", mode = "ask" } })
  local previous = last("session.active.command.apply")
  controller.task_transition({ action = "permission", change = { kind = "set_approval", mode = "ask" } })
  local latest = last("session.active.command.apply")
  assert(previous.spec.params.operation_id ~= latest.spec.params.operation_id)
  assert(configured(3, "deny"))
  previous.callback({ state = "completed" })
  assert(not configured(2, "ask") and state.session.approval_mode == "deny" and activity.busy(state),
    "stale configuration replaced the committed settings or active exchange")
  latest.callback(nil, "cleanup did not settle", { code = "request_failed" })
  assert(activity.busy(state) and state.execution_notice == "cleanup did not settle" and #failures == 1)
  assert(#requests == 2, "command replies initiated view-owned recovery")
  for _, mode in ipairs({ "n", "i" }) do
    reset()
    local composer = buffer.scratch()
    vim.api.nvim_set_current_buf(composer)
    require("forge.shared.keymaps").setup_view_keymaps(composer, "harness", controller.composer_command_set())
    keymap.invoke("<S-Tab>", { mode = mode })
    eq(last("session.active.command.apply").spec.params.change.kind, "toggle_write_enabled")
    assert(state.session.approval_mode == "ask", "Shift-Tab changed unconfirmed approval state")
    vim.api.nvim_buf_delete(composer, { force = true })
  end
  reset()
  state.host_error, state.execution_notice = "host stopped", "Reopen Harness"
  state.queue = { { text = "keep queued", task_id = "task" } }
  controller.cancel_turn()
  controller.render()
  assert(#requests == 0 and #state.queue == 1 and not activity.busy(state))
end

T["indexed_admission_keeps_the_authored_draft_in_one_prompt"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local input = require("forge.views.harness.input_state")
  local attachment = require("forge.views.harness.attachment")
  local requests = mock_client.respond({
    ["session.active.input.get"] = { revision = 0, control_revision = 0, suspended = false, messages = {} },
  }, { unknown = "record" })
  stub(controller, "render", function() end)
  stub(controller, "refresh_winbar", function() end)
  state.session = { id = "indexed-composer", provider = "mock", model = "old" }
  state.capability = { model_selection = true, effort_selection = true }
  state.prompt_recall = true
  state.model_provider = "mock"
  state.model_list = { { id = "chosen", reasoning = { "high" } } }
  state.composer_buf = buffer.scratch()
  state.composer_win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(state.composer_win, state.composer_buf)
  state.presentation = { capture_prompt = function()
    return { document = "composer", buffer = state.composer_buf, is_current = function() return true end }
  end }
  attachment.attach(state.composer_buf, function() end)
  input.attach(state, function() end)

  local prefix, body = "/model chosen high ", "Inspect Report"
  local selected = "C:/report.txt"
  buffer.set(state.composer_buf, prefix .. body)
  attachment.restore(state.composer_buf, { selected })
  controller.queue_submit()
  local queued = requests[2].spec.params.action.message
  eq(queued.text, body)
  eq(queued.authored, { text = prefix .. body, attachments = { selected } })
  eq(queued.attachments, { selected })

  buffer.set(state.composer_buf, "Ordinary prompt")
  controller.submit()
  local prompt = requests[3].spec.params.action.message
  eq(prompt.text, "Ordinary prompt")
  eq(prompt.authored, nil)
  buffer.set(state.composer_buf, "Steer")
  controller.steer_submit()
  eq(requests[4].spec.params.action.message.text, "Steer")
  eq(vim.tbl_map(function(request) return request.spec.method end, requests), {
    "session.active.input.get", "session.active.input.apply", "session.active.input.apply", "session.active.input.apply",
  })
  require("forge.views.harness.prompt_history").previous()
  eq(#requests, 4)
  for index = 4, 2, -1 do
    requests[index].callback({ revision = index, snapshot = { revision = index, messages = {}, suspended = false } })
  end
  eq(requests[5].spec.method, "session.prompt.history.recall")
  eq(requests[5].spec.params, {})
end

T["queued_model"] = function()
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local input = require("forge.views.harness.input_state")
  local host = dofile("nvim/lua/forge/tests/support/input.lua").new(state)
  local warnings = {}
  controller.render = function() end
  controller.refresh_winbar = function() end
  require("forge.views.harness.prompt_history").record = function() end
  require("forge.infra.notifications").warn = function(message) warnings[#warnings + 1] = message end
  require("forge.infra.notifications").error = function(message) error(message) end
  client.request = function(request_specification, callback)
    local method = request_specification.method
    local parameters = request_specification.params or {}

    assert(host.request(method, parameters, callback), method)
  end
  state.session = { id = "queued-model", provider = "mock", model = "old" }
  state.capability = { model_selection = true, effort_selection = true }
  state.model_provider = "mock"
  state.model_list = {
    { id = "chosen", reasoning = { "xhigh" } },
    { id = "another", reasoning = { "high" } },
    { id = "settings-only", reasoning = { "high" } },
    { id = "immediate", reasoning = { "high" } },
  }
  state.composer_buf = buffer.scratch()
  state.presentation = { follow_tail = function() end }
  state.queue = {}
  input.attach(state, function() end)
  buffer.set(state.composer_buf, "/model chosen xhigh explain this\nand this")
  controller.queue_submit()
  eq(state.session.model, "old")
  eq(#state.queue, 0)
  host.flush()
  eq(#state.queue, 1)
  local queued = state.queue[1]
  assert(queued.config.model == "chosen" and queued.config.effort == "xhigh")
  eq(queued.text, "explain this\nand this")
  controller.edit_queued(-1)
  buffer.set(state.composer_buf, "/model another impossible never send")
  controller.submit()
  assert(#warnings == 1 and state.queue_edit, "invalid effort committed the edit")
  eq(queued.config.model, "chosen")
  buffer.set(state.composer_buf, "/model another high revised prompt")
  controller.submit()
  assert(queued.config.model == "chosen" and queued.text == "explain this\nand this")
  assert(state.session.model == "old", "pending input edit changed provider configuration")
  host.flush()
  assert(queued.config.model == "another" and queued.config.effort == "high")
  eq(queued.text, "revised prompt")
  local configured
  controller.configure = function(config)
    configured = config
  end
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, true)
  state.execution_busy = true
  buffer.set(state.composer_buf, "/model settings-only high")
  controller.queue_submit()
  assert(#state.queue == 1 and configured == nil, "queueing a model-only selection configured the active turn")
  host.flush()
  assert(#state.queue == 2 and configured == nil, "queue acknowledgement configured the active turn")
  local settings = state.queue[2]
  assert(settings.text == "" and settings.config.model == "settings-only" and settings.config.effort == "high")
  assert(settings.intent == "queue" and state.session.model == "old" and state.task_config == nil)
  assert(buffer.line(state.composer_buf, 1) == "", "queued command stayed in the composer")
  local editor = require("forge.views.harness.queue_editor")
  assert(editor.staging(state)[2].text == "/model settings-only high", "queued configuration was invisible")
  controller.edit_queued(-1)
  assert(buffer.line(state.composer_buf, 1) == "/model settings-only high",
    "editing lost the queued model command")
  controller.submit()
  host.flush()
  assert(state.queue[2] == settings and settings.config.model == "settings-only" and settings.text == "",
    "saving a configuration-only entry removed it")
  assert(configured == nil and state.session.model == "old", "editing configured the active turn")
  buffer.set(state.composer_buf, "/model immediate high")
  controller.submit()
  assert(#state.queue == 2 and configured.model == "immediate", "the model change did not configure the active turn")
  eq(#warnings, 1)
end

-- `/model` naming the model and effort the session already uses sent a configuration that changed
-- nothing and said nothing, so the command looked ignored.
T["model_command_that_changes_nothing_clears_the_composer_and_says_so"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local notifications = require("forge.infra.notifications")
  local notice_list, configured = {}, {}
  notifications.info = function(message) notice_list[#notice_list + 1] = message end
  notifications.warn = function(message) error(message) end
  notifications.error = function(message) error(message) end
  require("forge.views.harness.prompt_history").record = function() end
  controller.configure = function(next_config) configured[#configured + 1] = next_config end
  state.session = { id = "unchanged-model", provider = "mock", model = "gpt-same", effort = "high" }
  state.capability = { model_selection = true, effort_selection = true }
  state.model_provider, state.model_list = "mock", { { id = "gpt-same", reasoning = { "low", "high" } } }
  state.composer_buf = buffer.scratch()
  for _, command in ipairs({ "/model gpt-same", "/model gpt-same high" }) do
    buffer.set(state.composer_buf, { command })
    controller.submit()
    eq(buffer.line(state.composer_buf, 1), "")
  end
  eq({ #configured, #notice_list }, { 0, 2 })
  for _, notice in ipairs(notice_list) do assert(notice:find("gpt-same", 1, true) and notice:find("already", 1, true), notice) end
  buffer.set(state.composer_buf, { "/model gpt-same low" })
  controller.submit()
  eq(configured, { { model = "gpt-same", effort = "low" } })
end

-- `/model Haiku 5.5`, the winbar's own model text, was split into the model `Haiku` and the
-- thinking level `5.5`; the winbar showed that pending pair until the host refused the unknown id.
T["model_command_resolves_display_names_and_refuses_unknown_names_before_sending"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local notifications = require("forge.infra.notifications")
  local requests = mock_client.record()
  local error_list, winbar_selections = {}, {}
  notifications.error = function(message) error_list[#error_list + 1] = message end
  notifications.warn = function(message) error(message) end
  notifications.info = function(message) error(message) end
  require("forge.views.harness.prompt_history").record = function() end
  controller.refresh_winbar = function()
    winbar_selections[#winbar_selections + 1] = vim.deepcopy(state.configuration_requests or {})
  end
  controller.render = function() end
  state.session = { id = "named-model", provider = "mock", model = "opus", effort = "default" }
  state.capability = { model_selection = true, effort_selection = true }
  state.model_provider, state.model_list = "mock", {
    { id = "opus", label = "Opus 5.5", reasoning = { "low", "high" } },
    { id = "haiku", label = "Haiku 5.5", reasoning = { "low", "high" } },
    { id = "twin-a", label = "Twin" },
    { id = "twin-b", label = "Twin" },
  }
  state.composer_buf = buffer.scratch()
  for _, command in ipairs({ "/model Sonnet 5.5", "/model Twin", "/model haiku 5.5 extreme" }) do
    buffer.set(state.composer_buf, { command })
    controller.submit()
    eq(buffer.line(state.composer_buf, 1), command)
  end
  eq(#requests, 0)
  eq(winbar_selections, {})
  eq(#error_list, 3)
  assert(error_list[1]:find("haiku (Haiku 5.5)", 1, true) and error_list[1]:find("opus (Opus 5.5)", 1, true), error_list[1])
  assert(error_list[2]:find("twin-a (Twin)", 1, true) and error_list[2]:find("twin-b (Twin)", 1, true), error_list[2])
  assert(error_list[3]:find("extreme", 1, true) and error_list[3]:find("low, high", 1, true), error_list[3])
  buffer.set(state.composer_buf, { "/model haiku 5.5" })
  controller.submit()
  eq(buffer.line(state.composer_buf, 1), "")
  buffer.set(state.composer_buf, { "/model HAIKU 5.5 high" })
  controller.submit()
  -- The second change waits for the first request's answer, then leaves on its own.
  eq(#requests, 1)
  requests[1].callback({})
  local configured = {}
  for _, request in ipairs(requests) do configured[#configured + 1] = { request.spec.method, request.spec.params } end
  eq(configured, { { "session.active.configure", { model = "haiku" } },
    { "session.active.configure", { model = "haiku", effort = "high" } } })
  eq(#error_list, 3)
end

-- Two thinking changes about a second apart each stopped and replayed the running turn, and the
-- second interrupted the first one's replay. Changes made while a request is in flight now leave
-- as one merged request once it answers.
T["configuration_changes_made_during_a_request_leave_as_one_merged_request"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local requests = mock_client.record()
  local applied = {}
  controller.refresh_winbar = function() end
  controller.render = function() end
  state.session = { id = "merged-configuration", provider = "mock", model = "opus", effort = "low" }
  controller.configure({ effort = "high" }, function(ok) applied[#applied + 1] = { "first", ok } end)
  controller.configure({ effort = "medium" }, function(ok) applied[#applied + 1] = { "second", ok } end)
  controller.configure({ access = { write_access = "off" } }, function(ok) applied[#applied + 1] = { "third", ok } end)
  eq(#requests, 1)
  eq(requests[1].spec.params, { effort = "high" })
  eq(#state.configuration_requests, 3)
  requests[1].callback({})
  eq(#requests, 2)
  eq(requests[2].spec.params, { effort = "medium", access = { write_access = "off" } })
  eq(applied, { { "first", true } })
  requests[2].callback({})
  eq(applied, { { "first", true }, { "second", true }, { "third", true } })
  eq(#state.configuration_requests, 0)
end

T["merge_configuration_change_keeps_earlier_nested_fields_and_replaces_lists"] = function()
  local controller = require("forge.views.harness.controller")
  eq(controller.merge_configuration_change(
    { effort = "low", access = { write_access = "off", readable_directory = { "a", "b" } } },
    { effort = "high", access = { readable_directory = { "c" } } }
  ), { effort = "high", access = { write_access = "off", readable_directory = { "c" } } })
end

T["input_render_burst"] = function()
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local requests = mock_client.record()
  local receive, renders = nil, 0
  client.session_events_subscribe = function(callback) receive = callback return function() end end
  controller.render = function() renders = renders + 1 end
  controller.attach_transcript = function() end
  require("forge.views.harness.workspace").attach = function() end
  require("forge.views.harness.prompt_history").attach = function() end
  state.session = { id = "render-burst", provider = "mock" }
  state.composer_buf, state.transcript_buf = buffer.scratch(), buffer.scratch()
  controller.attach()
  requests[1].callback({ revision = 0, messages = {}, suspended = false })
  for revision = 1, 100 do
    receive("input_changed", { revision = revision, upsert = {
      { id = "queued", text = tostring(revision), revision = revision, delivery = "queued" },
    }, removed = {} }, state.session.id)
  end
  -- Queue correctness cannot wait for the scheduled presentation work.
  eq(state.queue[1].text, "100")
  eq(renders, 0)
  wait_until(function() return renders > 0 end, "input burst was never rendered")
  eq(renders, 1)
end

T["unavailable_queue_edit_submit"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local input = require("forge.views.harness.input_state")
  local requests = mock_client.record()
  local warnings, saved = {}, {}
  controller.refresh_winbar = function() end
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.views.harness.prompt_history"), "record", function(draft) saved[#saved + 1] = draft end)
  require("forge.infra.notifications").warn = function(message) warnings[#warnings + 1] = message end
  state.session = { id = "missing-edit", provider = "mock" }
  state.composer_buf = buffer.scratch()
  state.presentation = {
    follow_tail = function() end,
    capture_prompt = function()
      return { buffer = state.composer_buf, document = "composer", is_current = function() return true end }
    end,
  }
  state.queue = {}
  input.attach(state, function() end)
  requests[1].callback({ revision = 1, messages = {
    { id = "queued", revision = 1, text = "original", delivery = "queued", attachments = {} },
  }, suspended = false })
  buffer.set(state.composer_buf, "earlier draft")
  controller.edit_queued(-1)
  input.receive(state, { revision = 2, removed = { "queued" }, upsert = {} })
  buffer.set(state.composer_buf, "new prompt")
  controller.submit()
  eq(state.queue_edit, nil)
  eq(buffer.text(state.composer_buf), "new prompt")
  eq(saved, { { text = "earlier draft", attachments = {} } })
  eq(#warnings, 1)
  eq(requests[#requests].spec.params.action.kind, "release")
  controller.submit()
  eq(requests[#requests].spec.params.action.kind, "submit")
  eq(requests[#requests].spec.params.action.message.text, "new prompt")
  eq(buffer.text(state.composer_buf), "")
end

T["retry_input_resumes_a_paused_queue"] = function()
  -- After an interrupt the queue stays paused with ordinary queued rows and no failed one. The
  -- retry key is the documented way to resume it; a failed row is still retried first.
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local input = require("forge.views.harness.input_state")
  local requests = mock_client.record()
  state.session = { id = "paused-queue", provider = "mock" }
  state.composer_buf = buffer.scratch()
  input.attach(state, function() end)
  requests[1].callback({ revision = 1, control_revision = 4, suspended = true, messages = {
    { id = "queued", revision = 1, text = "follow-up", delivery = "queued", intent = "queue", attachments = {} },
  } })
  local retry = require("forge.shared.view_command_set").action(controller.command_set(), "retry_input").run
  retry({})
  local action = requests[#requests].spec.params
  eq({ action.action.kind, action.control_revision }, { "resume", 4 })
  requests[1].callback({ revision = 2, control_revision = 4, suspended = true, messages = {
    { id = "queued", revision = 1, text = "follow-up", delivery = "queued", intent = "queue", attachments = {} },
    { id = "failed", revision = 2, text = "unsent", delivery = "failed", error = "Interrupted before provider dispatch",
      intent = "auto", attachments = {} },
  } })
  retry({})
  eq({ requests[#requests].spec.params.action.kind, requests[#requests].spec.params.action.id }, { "retry", "failed" })
end

T["queue_clear_discards_waiting_and_failed_follow_ups"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local input = require("forge.views.harness.input_state")
  local requests = mock_client.record()
  state.session = { id = "clear-queue", provider = "mock" }
  state.composer_buf = buffer.scratch({ "/queue clear" })
  input.attach(state, function() end)
  state.input.drafts = {
    { id = "rejected", text = "Unsent draft", local_only = true, draft_state = "rejected" },
    { id = "pending", text = "Submitting draft", local_only = true, draft_state = "pending", intent = "queue" },
  }
  requests[1].callback({ revision = 1, control_revision = 4, suspended = true, messages = {
    { id = "queued", revision = 1, text = "Next prompt", delivery = "queued", intent = "queue" },
    { id = "failed", revision = 2, text = "Failed prompt", delivery = "failed" },
    { id = "continuation", revision = 1, text = "Continue task", delivery = "queued", purpose = { kind = "task_continuation" } },
    { id = "running", revision = 1, text = "Running prompt", delivery = "delivering", route = "turn" },
  } })

  controller.submit()

  eq(buffer.text(state.composer_buf), "")
  eq(#requests, 3)
  for index, id in ipairs({ "queued", "failed" }) do
    local spec = requests[index + 1].spec
    eq(spec.method, "session.active.input.apply")
    eq(spec.params.action, { kind = "remove", id = id, revision = index })
    eq(spec.params.control_revision, 4)
  end
  eq(vim.tbl_map(function(entry) return entry.id end, state.input.drafts), { "pending" })
  eq(state.queue, {})
  eq(vim.iter(state.input.confirmed):any(function(entry) return entry.id == "continuation" end), true)
  eq(state.input.suspended, true)
end

T["unconfirmed_local_submission_can_be_discarded_without_retrying"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local input = require("forge.views.harness.input_state")
  local requests = mock_client.record()
  local picker = require("forge.views.picker")
  local opened
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(picker, "open", function(options) opened = options end)
  state.session = { id = "unconfirmed-queue", provider = "mock" }
  state.composer_buf = buffer.scratch()
  input.attach(state, function() end)
  state.input.drafts = {
    { id = "unknown", revision = 3, text = "Submission unconfirmed", local_only = true, draft_state = "unknown" },
  }
  requests[1].callback({ revision = 1, suspended = true, messages = {} })
  local retry = require("forge.shared.view_command_set").action(controller.command_set(), "retry_input").run
  retry({})
  eq(opened ~= nil, true)
  eq(#requests, 1)
  local discard = opened.page_list[1].option_list[1]
  opened.on_confirm({ option = discard })
  eq(#requests, 1)
  eq(state.input.drafts, {})
end

T["deferred_submit_keeps_the_originating_composer"] = function()
  local session = require("forge.session")
  local controller = require("forge.views.harness.controller")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local origin, destination = session.harness, session.new_harness_state()
  origin.composer_buf, destination.composer_buf = buffer.scratch(), buffer.scratch()
  buffer.set(origin.composer_buf, { "Origin draft" })
  buffer.set(destination.composer_buf, { "Other draft" })
  local scheduled, submitted
  stub(vim, "schedule", function(callback) scheduled = callback end)
  stub(controller, "submit", function() submitted = session.harness end)
  notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  local submit = require("forge.shared.view_command_set").action(controller.command_set(), "submit").run
  submit({})
  session.select_harness(destination)
  scheduled()
  eq(submitted == destination, false)
  eq(buffer.text(destination.composer_buf), "Other draft")
end

-- Composer submission and Stop cross the paste boundary in keypress order. A submit captures
-- its queue control at the key, so an earlier draft still belongs to the Stop that follows it.
T["submit_and_stop_cross_the_paste_boundary_in_keypress_order"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local input_state = require("forge.views.harness.input_state")
  local view_command_set = require("forge.shared.view_command_set")
  require("forge.views.harness.prompt_history").record = function() end
  controller.render, controller.refresh_winbar = function() end, function() end
  local requests = mock_client.record()
  state.session = { id = "interrupt-order", provider = "mock", model = "test" }
  state.runtime_epoch = "interrupt-order-owner"
  state.composer_buf = buffer.scratch()
  vim.api.nvim_set_current_buf(state.composer_buf)
  state.capability = { native_steer = true }
  state.presentation = { capture_prompt = function()
    return { buffer = state.composer_buf, document = "composer", is_current = function() return true end }
  end }
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, true)
  input_state.attach(state, function() end)
  requests[1].callback({ revision = 1, control_revision = 4, suspended = false, messages = {} })
  local command_set = controller.command_set()
  local function press(name) view_command_set.action(command_set, name).run({}) end
  local function submissions()
    return vim.tbl_filter(function(request) return request.spec.method == "session.active.input.apply" end, requests)
  end
  buffer.set(state.composer_buf, { "typed before the interrupt" })
  press("steer")
  press("cancel")
  eq(#requests, 1)
  wait_until(function() return #requests >= 3 end, "the deferred submission and Stop were not sent")
  eq(requests[2].spec.method, "session.active.input.apply")
  local cancellation = requests[3]
  eq(cancellation.spec.method, "session.active.turn.cancel")
  local early = submissions()[1].spec.params
  eq(early.action.message.text, "typed before the interrupt")
  eq({ early.control_revision, early.after_control }, { 4, nil })
  -- A submission pressed after the interrupt follows it, so the host resumes the queue with it.
  buffer.set(state.composer_buf, { "typed after the interrupt" })
  press("steer")
  wait_until(function() return #submissions() == 2 end, "the later submission was never sent")
  local late = submissions()[2].spec.params
  eq({ late.action.message.text, late.after_control },
    { "typed after the interrupt", cancellation.spec.params.operation_id })
end

T["paused_queue_heading_names_the_resume_key"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local input = require("forge.views.harness.input_state")
  local requests = mock_client.record()
  local paused = {}
  state.session = { id = "paused-heading", provider = "mock", model = "test" }
  state.composer_buf = buffer.scratch()
  state.transcript_win = vim.api.nvim_get_current_win()
  state.command_set = controller.command_set()
  state.presentation = { transcript = {}, status_view = {
    render = function(_, context) paused[#paused + 1] = context.queue_pause_hint or false end,
  } }
  input.attach(state, function() end)
  requests[1].callback({ revision = 1, suspended = true, messages = {
    { id = "queued", revision = 1, text = "follow-up", delivery = "queued", intent = "queue", attachments = {} },
  } })
  controller.refresh_winbar()
  eq(paused[#paused], "<M-r> resume")
  input.receive(state, { revision = 2, suspended = false, upsert = {}, removed = {} })
  controller.refresh_winbar()
  eq(paused[#paused], false)
end

T["stop_prepends_restored_drafts_and_orders_their_attachment_paths"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local attachment = require("forge.views.harness.attachment")
  local input_state = require("forge.views.harness.input_state")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local requests = mock_client.record()
  stub(controller, "render", function() end)
  state.session = { id = "stop-draft", provider = "mock" }
  input_state.attach(state, function() end)
  requests[1].callback({ revision = 1, control_revision = 5, suspended = false, messages = {} })
  state.composer_buf = buffer.scratch()
  vim.api.nvim_set_current_buf(state.composer_buf)
  attachment.attach(state.composer_buf, function() end)
  buffer.set(state.composer_buf, { "text at keypress" })

  controller.cancel_turn()
  local stop = requests[#requests]
  eq(stop.spec.method, "session.active.turn.cancel")
  buffer.set(state.composer_buf, { "typed later" })
  local current = "C:/new.txt"
  attachment.restore(state.composer_buf, { current })
  vim.api.nvim_win_set_cursor(0, { 1, 5 })
  local steer = "λ first"
  local follow_up = "queued next"
  local carried = "C:/old.txt"
  stop.callback({ input_control_revision = 6, restored_drafts = {
    { text = steer, attachments = { carried } },
    { text = follow_up, attachments = {} },
  }, restored_draft_ids = { { id = "stop-copy-old", revision = 1 }, { id = "stop-copy-next", revision = 2 } } })

  local restored = attachment.capture(state.composer_buf)
  eq(restored.text, steer .. "\n\n" .. follow_up .. "\n\n" .. "typed later")
  eq(vim.api.nvim_win_get_cursor(0), { 5, 5 })
  eq(restored.attachments, { carried, current })
  eq(requests[3].spec.method, "session.active.input.apply")
  eq(requests[3].spec.params.control_revision, 6)
  eq(requests[3].spec.params.action, { kind = "remove", id = "stop-copy-old", revision = 1 })
  eq(requests[4].spec.params.action, { kind = "remove", id = "stop-copy-next", revision = 2 })
end

T["steering_interrupt_uses_the_current_session_without_editor_input_ids"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local requests = mock_client.record()
  state.session = { id = "interrupt", provider = "mock" }

  controller.interrupt_turn()

  eq(#requests, 1)
  eq(requests[1].spec, { session_id = "interrupt", method = "session.active.turn.interrupt" })
end

-- Nothing sends a paused queue's messages until it is resumed, so every frame between the stop and
-- the resume says so: while the exchange stops, while a message sent as the stop landed still
-- reads `[submitting]`, in the frame a `/compact` is submitted, while it runs, and as it ends.
T["paused_queue_heading_stays_in_every_frame_until_resumed"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local activity_fixture = dofile("nvim/lua/forge/tests/support/activity.lua")
  state.input = { suspended = true }
  state.queue = { { text = "queued follow-up", delivery = "queued" } }
  local paused_hint = controller.paused_queue_hint(state)
  eq(paused_hint, "<M-r> resume")
  activity_fixture.set_busy(state, true)
  local frames = {
    { kind = "stopping" },
    { kind = "idle" },
    { kind = "working", activity = "handing_off" },
    { kind = "compacting" },
    { kind = "working" },
  }
  for _, status in ipairs(frames) do
    state.status = status
    eq({ status.kind, controller.paused_queue_hint(state) }, { status.kind, paused_hint })
  end
  state.queue = { { text = "sent as the stop landed", local_only = true, draft_state = "pending" } }
  eq(controller.paused_queue_hint(state), paused_hint)
  state.input.suspended = false
  eq(controller.paused_queue_hint(state), nil)
end

-- A failed message waits for its retry and keeps the follow-ups behind it, so the heading says
-- the queue is held and names the key that retries the failed message, also once a newer prompt
-- has resumed delivery.
T["queue_heading_names_the_retry_key_while_a_failed_message_holds_follow_ups"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local failed = { text = "failed prompt", delivery = "failed", error = "Provider did not confirm" }
  local follow_up = { text = "queued follow-up", delivery = "queued" }
  state.input, state.queue = { suspended = true }, { failed, follow_up }
  eq(controller.paused_queue_hint(state), "<M-r> retry")
  state.input.suspended = false
  eq(controller.paused_queue_hint(state), "<M-r> retry")
  state.queue = { failed }
  eq(controller.paused_queue_hint(state), nil)
  state.queue = { follow_up }
  eq(controller.paused_queue_hint(state), nil)
end

T["delivered_queue_edit_settles_without_a_keypress"] = function()
  -- When delivery wins the race with an edit reservation, the composer must not keep the sent text
  -- as an edit nobody can save. Unchanged text gives way to the earlier draft; changed text stays.
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local warnings, infos = {}, {}
  require("forge.infra.notifications").warn = function(message) warnings[#warnings + 1] = message end
  require("forge.infra.notifications").info = function(message) infos[#infos + 1] = message end
  for _, case in ipairs({
    { typed = nil, composer = "earlier draft", notices = { 0, 1 } },
    { typed = "my changed text", composer = "my changed text", notices = { 1, 0 } },
  }) do
    warnings, infos = {}, {}
    local requests = mock_client.record()
    local receive
    client.session_events_subscribe = function(callback) receive = callback return function() end end
    controller.render = function() end
    controller.refresh_winbar = function() end
    controller.attach_transcript = function() end
    require("forge.views.harness.workspace").attach = function() end
    require("forge.views.harness.prompt_history").attach = function() end
    state.input, state.queue_edit, state.presentation = nil, nil, nil
    state.session = { id = "delivered-edit", provider = "mock" }
    state.composer_buf, state.transcript_buf = buffer.scratch(), buffer.scratch()
    controller.attach()
    requests[1].callback({ revision = 1, suspended = false, messages = {
      { id = "queued", revision = 1, text = "original", delivery = "queued", intent = "queue", attachments = {} },
    } })
    buffer.set(state.composer_buf, "earlier draft")
    controller.edit_queued(-1)
    eq(buffer.text(state.composer_buf), "original")
    if case.typed then buffer.set(state.composer_buf, case.typed) end
    receive("input_changed", { revision = 2, removed = {}, upsert = {
      { id = "queued", revision = 2, text = "original", delivery = "delivering", route = "turn", attachments = {} },
    } }, state.session.id)
    wait_until(function() return state.queue_edit == nil end, "the delivered edit stayed open")
    eq(buffer.text(state.composer_buf), case.composer)
    eq({ #warnings, #infos }, case.notices)
  end
end

T["session_name"] = function()
  local client = require("forge.client")
  local controller = require("forge.views.harness.controller")
  local state = require("forge.session").harness
  local refreshes = 0
  local generation = 1
  client.host_get_generation = function() return generation end
  local requests = mock_client.record()
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  controller.refresh_winbar = function() refreshes = refreshes + 1 end
  state.session = { id = "session", name = "Existing name", model = "selected", effort = "high" }
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, true)
  -- The host owns configuration and Lua keeps no unconfirmed selection, so name generation uses
  -- the session's applied model.
  controller.rename_session("")
  assert(requests[1].spec.params.operation == "session_name" and requests[1].spec.params.model == "selected",
    vim.inspect(requests[1]))
  eq(state.rename_status, "Generating session name…")
  assert(state.session.name == "Existing name" and state.session.effort == "high" and require("forge.views.harness.activity").busy(state))
  requests[1].callback({ text = "Terminal status fixes" })
  eq(state.rename_status, "Generating session name…")
  assert(requests[2].spec.method == "session.active.rename" and requests[2].spec.params.expected_name == "Existing name")
  requests[2].callback({ name = "Terminal status fixes", model = "stale model" })
  assert(state.session.name == "Terminal status fixes" and state.session.model == "selected")
  assert(refreshes == 2 and #errors == 0 and state.rename_status == nil)

  controller.rename_session("")
  local generated = requests[#requests]
  controller.rename_session("Manual name")
  local manual = requests[#requests]
  manual.callback({ name = "Manual name" })
  local count = #requests
  generated.callback({ text = "Stale name" })
  assert(#requests == count and state.session.name == "Manual name")

  controller.rename_session("")
  local older = requests[#requests]
  controller.rename_session("")
  older.callback({ text = "Older generated name" })
  eq(requests[#requests].spec.params.operation, "session_name")
  assert(state.rename_status == "Generating session name…", "stale generation cleared newer progress")
  requests[#requests].callback(nil, "generation failed")
  assert(errors[1].message == "generation failed" and state.session.name == "Manual name")
  assert(state.rename_status == nil, "failed generation retained its status")
  controller.rename_session("")
  requests[#requests].callback({ text = "  " })
  assert(#errors == 2 and state.session.name == "Manual name")

  controller.rename_session("")
  local before_restart = requests[#requests]
  generation = 2
  count = #requests
  before_restart.callback({ text = "Late reply" })
  assert(#requests == count and state.rename_status == nil)
  controller.rename_session("")
  local other_session = requests[#requests]
  state.session = { id = "other", name = "Other session", model = "default", resolved_model = "private-alias" }
  other_session.callback({ text = "Wrong session" })
  eq(state.session.name, "Other session")
  controller.rename_session("Must fail visibly")
  local storage_failure = "SQLite contention prevented this operation (configured lock wait: 5 seconds)"
  requests[#requests].callback(nil, storage_failure)
  assert(errors[#errors].message == storage_failure, "storage error did not reach the Neovim notification")
  assert(state.session.name == "Other session", "failed storage write changed the displayed name")
  controller.rename_session("")
  assert(requests[#requests].spec.session_id == "other" and requests[#requests].spec.params.model == "default")
  state.composer_buf = buffer.scratch()
  require("forge.views.harness.prompt_history").record = function() end
  for _, command in ipairs({ "/rename", "/r" }) do
    count = #requests
    buffer.set(state.composer_buf, { command })
    controller.submit()
    eq(#requests, count + 1)
    eq(requests[#requests].spec.params.operation, "session_name")
    eq(buffer.line(state.composer_buf, 1), "")

    buffer.set(state.composer_buf, { command .. " Explicit title" })
    controller.submit()
    eq(#requests, count + 2)
    eq(requests[#requests].spec.method, "session.active.rename")
    eq(requests[#requests].spec.params.name, "Explicit title")
    eq(buffer.line(state.composer_buf, 1), "")
  end
end

T["submit_steering"] = function()
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local input = require("forge.views.harness.input_state")
  local host = dofile("nvim/lua/forge/tests/support/input.lua").new(state)
  local controls, transitions = {}, {}
  require("forge.views.harness.prompt_history").record = function() end
  controller.render, controller.refresh_winbar = function() end, function() end
  state.composer_buf = buffer.scratch()
  state.session = { id = "steering-task" }
  state.presentation = { capture_prompt = function()
    return { buffer = state.composer_buf, document = "composer", is_current = function() return true end }
  end }
  controller.task_transition = function(action, _, completed)
    transitions[#transitions + 1] = { action = action, completed = completed }
  end
  client.request = function(request, callback)
    assert(request.session_id == "steering-task", "submission changed its session owner")
    if host.request(request.method, request.params, callback) then return end
    controls[#controls + 1] = { request = request, callback = callback }
  end
  input.attach(state, function() end)
  local function submitted(message, intent, submit)
    local before = #host.requests
    buffer.set(state.composer_buf, { message })
    submit()
    assert(#host.requests == before + 1, "composer message was not admitted")
    local request = host.requests[#host.requests].parameters.action
    assert(request.kind == "submit" and request.message.text == message and request.message.intent == intent)
    host.flush()
  end

  for _, scenario in ipairs({
    { busy = true, native_steer = true },
    { busy = true, native_steer = false },
    { busy = false, configuring = true },
    { busy = true, task_operation = { action = "configure", state = "accepted" } },
    { busy = true, status = { kind = "waiting_for_agent", agent_count = 2 } },
  }) do
    dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, scenario.busy)
    state.configuring = scenario.configuring
    state.task_operation, state.status = scenario.task_operation, scenario.status
    state.capability = { native_steer = scenario.native_steer }
    submitted("Follow up through server admission", "auto", controller.submit)
    submitted("Explicit follow-up", "auto", controller.steer_submit)
    submitted("Keep this queued", "queue", controller.queue_submit)
  end
  local clarification_target = { owner = "plan", id = "selected-plan", set_id = "questions", revision = 3, question_id = "q2" }
  input.submit(state, "Explain the selected question", {}, "auto", nil, nil, nil, clarification_target)
  local scoped_submission = host.requests[#host.requests].parameters
  assert(vim.deep_equal(scoped_submission.target, clarification_target), "clarification target was dropped")
  assert(scoped_submission.action.message.purpose.kind == "user", "UI manufactured an internal input purpose")
  host.flush()

  state.task_operation = nil
  for _, command in ipairs({ { "/plan Convert to X", "plan", "Convert to X" },
    { "/goal Complete X", "goal", "Complete X" } }) do
    local before = #host.requests
    buffer.set(state.composer_buf, { command[1] })
    controller.submit()
    local transition = transitions[#transitions].action
    assert(transition.action == command[2] and transition.text == command[3])
    assert(#host.requests == before, "task command became a provider steering message")
  end

  state.pending_steer = { { text = "Pending steering" } }
  local retained = vim.deepcopy(state.queue)
  local before = #host.requests
  buffer.set(state.composer_buf, { "Keep my unsent draft" })
  controller.cancel_turn()
  local transition_count = #transitions
  local cancellation = controls[#controls]
  assert(cancellation.request.method == "session.active.turn.cancel"
    and cancellation.request.params.restore_prompt_if_no_output == true)
  assert(buffer.line(state.composer_buf, 1) == "Keep my unsent draft" and #host.requests == before
    and vim.deep_equal(state.queue, retained))
  local control_count = #controls
  controller.cancel_turn()
  assert(#transitions == transition_count and #controls == control_count,
    "repeated cancellation submitted a second in-flight request")
  assert(buffer.line(state.composer_buf, 1) == "Keep my unsent draft" and #host.requests == before and vim.deep_equal(state.queue, retained))
  cancellation.callback({ cancel_requested = true })
  assert(buffer.line(state.composer_buf, 1) == "Keep my unsent draft" and vim.deep_equal(state.queue, retained))

  local child_action
  controller.agent_action = function(action, child_id) child_action = { action = action, id = child_id } end
  state.selected_agent_run_id = "selected-child"
  controller.cancel_turn()
  assert(child_action.action == "interrupt" and child_action.id == "selected-child")
  assert(#transitions == transition_count and #host.requests == before and buffer.line(state.composer_buf, 1) == "Keep my unsent draft")
end

T["undo_requires_native_conversation_rewind"] = function()
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local warnings = {}
  require("forge.infra.notifications").warn = function(message) warnings[#warnings + 1] = message end
  require("forge.infra.notifications").error = function(message) error(message) end
  state.session = { id = "undo-capability", model = "test" }
  local methods = {}
  client.request = function(request_specification, callback)
    methods[#methods + 1] = request_specification.method
    if request_specification.method == "session.active.exchange.recovery" then callback(vim.NIL, nil) end
  end
  -- A provider without native rewind gets a notice and no rollback request.
  state.capability = { native_conversation_rewind = false }
  controller.open_undo_picker()
  eq(methods, { "session.active.exchange.recovery" })
  eq(#warnings, 1)
  assert(warnings[1]:find("unsupported", 1, true), warnings[1])
  -- A rewinding provider proceeds to the interaction list.
  methods, warnings = {}, {}
  state.capability = { native_conversation_rewind = true }
  controller.open_undo_picker()
  eq(methods, { "session.active.exchange.recovery", "session.exchange.list" })
  eq(warnings, {})
end

T["background_picker_reconciles_status_with_the_inventory_it_lists"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  state.session = { id = "terminal-inventory", model = "test" }
  state.capability = { background_terminals = true }
  local adopted, opened = {}, {}
  state.presentation = { terminals = { adopt = function(inventory) adopted[#adopted + 1] = inventory end } }
  local picker = require("forge.views.picker")
  local open = picker.open
  picker.open = function(options) opened[#opened + 1] = options.page_list[1] end
  MiniTest.finally(function() picker.open = open end)
  local inventory = { supported = true, terminal = {} }
  mock_client.respond({ ["session.active.document"] = inventory })
  controller.open_background_picker()
  -- The status count follows the same read the picker lists, rather than an earlier push.
  eq(adopted, { inventory })
  eq(#opened, 1)
  eq(opened[1].option_list, {})
end

---Stub the collaborators a state read reaches after it applies a snapshot.
local function quiet_state_read(controller)
  controller.render, controller.refresh_winbar, controller.attach_transcript =
    function() end, function() end, function() end
  require("forge.views.harness.agent_picker").refresh = function() end
end

T["state_sync_retry"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  quiet_state_read(controller)
  notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local requests = mock_client.record()
  local timers = {}
  stub(vim, "defer_fn", function(callback, delay) timers[#timers + 1] = { callback = callback, delay = delay } end)
  state.session = { id = "retried" }
  local function reads()
    return vim.tbl_filter(function(request) return request.spec.method == "session.active.state.get" end, requests)
  end
  controller.synchronize_state()
  for attempt, delay in ipairs({ 1000, 2000, 4000 }) do
    reads()[attempt].callback(nil, "storage busy", { code = "storage" })
    assert(state.sync_error, "a failed read was not shown")
    eq(#timers, attempt)
    eq(timers[attempt].delay, delay)
    timers[attempt].callback()
    eq(#reads(), attempt + 1)
  end
  reads()[4].callback(nil, "storage busy", { code = "storage" })
  eq(#timers, 3)
  -- A later read that succeeds clears the failure and starts a fresh sequence for the next one.
  controller.synchronize_state()
  reads()[5].callback({ session = { id = "retried" } })
  assert(not state.sync_error and state.state_sync_retry == nil)
  controller.synchronize_state()
  reads()[6].callback(nil, "storage busy", { code = "storage" })
  eq(timers[4].delay, 1000)
  -- A retry superseded by a successful read issues nothing.
  controller.synchronize_state()
  reads()[7].callback({ session = { id = "retried" } })
  timers[4].callback()
  eq(#reads(), 7)
end

T["state_sync_keyed_by_session"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  quiet_state_read(controller)
  local requests = mock_client.record()
  state.session = { id = "first" }
  local settled = {}
  controller.synchronize_state(function(result, failure) settled[#settled + 1] = { result = result, failure = failure } end)
  local first = requests[#requests]
  -- An in-place switch issues a read for the new session instead of waiting on the old one.
  state.session = { id = "second" }
  controller.synchronize_state()
  local second = requests[#requests]
  assert(second ~= first and second.spec.session_id == "second", "the new session's read was suppressed")
  first.callback({ session = { id = "first" } })
  eq(state.session.id, "second")
  second.callback({ session = { id = "second" }, timeline_revision = 4 })
  eq(state.timeline_revision, 4)
  eq(#settled, 1)
  assert(settled[1].result and not settled[1].failure)
  -- A switch with no later read still reconciles the session the view now shows.
  controller.synchronize_state()
  local stale = requests[#requests]
  state.session = { id = "third" }
  stale.callback({ session = { id = "second" } })
  wait_until(function() return requests[#requests].spec.session_id == "third" end,
    "the shown session was never read after an in-place switch")
end

T["state_sync_rejects_a_snapshot_from_a_replaced_owner"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  quiet_state_read(controller)
  local requests = mock_client.record()
  state.session = { id = "same-session", name = "Before reconnect" }
  state.runtime_epoch = "outgoing-owner"
  controller.synchronize_state()
  local stale = requests[#requests]
  state.runtime_epoch, state.snapshot_revision = "current-owner", 1
  state.session.name = "Current owner"
  state.composer_buf = buffer.scratch()
  vim.api.nvim_buf_set_lines(state.composer_buf, 0, -1, false, { "Unsent composer text" })
  state.plan_question_open = true
  state.presented_question_key = "settled-question"
  local closed = 0
  stub(require("forge.views.harness.plan_question"), "close", function() closed = closed + 1 end)
  stale.callback({
    session = { id = "same-session", name = "Outgoing owner" },
    runtime_epoch = "outgoing-owner",
    snapshot_revision = 99,
    owner_publication = { receipt_id = "old-owner-page", through = 42 },
  })
  eq(state.session.name, "Current owner")
  eq(state.runtime_epoch, "current-owner")
  eq(state.publication_received, nil)
  eq(closed, 0)
  wait_until(function() return #requests == 2 end, "The current owner was never read")
  requests[2].callback({
    session = { id = "same-session", name = "Refreshed owner" },
    runtime_epoch = "current-owner",
    snapshot_revision = 2,
  })
  eq(state.session.name, "Refreshed owner")
  eq(state.presented_question_key, nil)
  eq(closed, 1)
  eq(vim.api.nvim_buf_get_lines(state.composer_buf, 0, -1, false), { "Unsent composer text" })
end

T["state_sync_preserves_receipts_from_invalidated_snapshots"] = function()
  ---@type table
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local snapshot = require("forge.views.harness.snapshot")
  quiet_state_read(controller)
  local requests = mock_client.record()
  state.session = { id = "invalidated-page", name = "current" }
  state.runtime_epoch, state.snapshot_revision = "current-owner", 5
  state.publication_cursor = 12
  controller.synchronize_state()
  local request = requests[#requests]
  state.state_invalidation = (state.state_invalidation or 0) + 1
  request.callback({ session = { id = "invalidated-page", name = "stale" },
    runtime_epoch = "current-owner", snapshot_revision = 4,
    owner_publication = { receipt_id = "cancel-page", after = 12, through = 13,
      events = { { sequence = 13, event = { payload = { retracted = "cancelled-input" } } } } } })
  eq(state.session.name, "current")
  eq(state.snapshot_revision, 5)
  eq(state.publication_cursor, 12)
  eq(snapshot.confirm_publication(state, { receipt_id = "cancel-page", runtime_epoch = "current-owner",
    after = 12, through = 13 }), true)
  eq(state.publication_cursor, 13)
  wait_until(function() return #requests == 2 end, "Invalidated snapshot was not refreshed")
  eq(requests[2].spec.params.publication_cursor, 13)
end

T["document_change_does_not_invalidate_reads"] = function()
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local requests = mock_client.record()
  local receive
  client.session_events_subscribe = function(callback) receive = callback return function() end end
  quiet_state_read(controller)
  require("forge.views.harness.workspace").attach = function() end
  require("forge.views.harness.prompt_history").attach = function() end
  state.session = { id = "streaming", provider = "mock" }
  state.runtime_epoch, state.status = "current-epoch", { kind = "working" }
  state.composer_buf, state.transcript_buf = buffer.scratch(), buffer.scratch()
  controller.attach()
  controller.synchronize_state()
  local read = requests[#requests]
  eq(read.spec.method, "session.active.state.get")
  receive("document_changed", { session_id = "streaming", revision = 3 }, "streaming")
  eq(state.timeline_revision, 3)
  local function state_reads()
    return #vim.tbl_filter(function(request) return request.spec.method == "session.active.state.get" end, requests)
  end
  local count = state_reads()
  read.callback({ session = state.session, runtime_epoch = "current-epoch", timeline_revision = 3 })
  vim.wait(20, function() return state_reads() > count end, 5)
  eq(state_reads(), count)
  -- A patch from an earlier epoch cannot raise the floor for the current one.
  receive("document_changed", { session_id = "streaming", revision = 900, runtime_epoch = "previous-epoch" }, "streaming")
  eq(state.timeline_revision, 3)
end

T["approval_waits_for_a_window"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local approval = require("forge.views.harness.approval")
  controller.refresh_winbar = function() end
  local opened = 0
  approval.open = function() opened = opened + 1 end
  state.session = { id = "closed-view" }
  state.approval = { { request_id = "late", execution_kind = "managed", targets = {} } }
  state.transcript_win, state.composer_win = nil, nil
  controller.present_approval()
  assert(opened == 0 and not state.approval_open and not state.presented_approval_id,
    "an approval without a window blocked its later presentation")
  state.transcript_win = vim.api.nvim_get_current_win()
  approval.open = function() error("picker host failed") end
  local failures = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  controller.present_approval()
  assert(#failures == 1 and not state.approval_open, "a failed presentation kept the approval marked open")
  approval.open = function() opened = opened + 1 end
  controller.present_approval()
  assert(opened == 1 and state.approval_open and state.presented_approval_id == "late")
end

---Report `mode` from `nvim_get_mode` for the rest of the case and return a setter.
local function stub_mode(initial)
  local mode = initial
  local original = vim.api.nvim_get_mode
  dofile("nvim/lua/forge/tests/support/stub.lua")(vim.api, "nvim_get_mode", function()
    return { mode = mode, blocking = false }
  end)
  MiniTest.finally(function() vim.api.nvim_get_mode = original end)
  return function(next_mode) mode = next_mode end
end

---Prepare an approval that waits in a view of the current tab, with presentation recorded.
local function held_approval_scene()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local approval = require("forge.views.harness.approval")
  controller.refresh_winbar = function() end
  local opened = {}
  approval.open = function(request) opened[#opened + 1] = "approval:" .. request.request_id end
  state.session = { id = "typing" }
  state.transcript_win = vim.api.nvim_get_current_win()
  state.composer_buf = buffer.scratch()
  state.approval = { { request_id = "typed-over", execution_kind = "managed", targets = {} } }
  return state, controller, opened
end

-- A popup that took focus while the user typed took the next letters as decisions; one such run
-- saved an "always allow" rule after a pause of a second, so no key timing decides. A popup never
-- opens by itself in Insert, Replace, or Command-line mode in any buffer: the request waits like
-- one the user dismissed, and leaving that mode opens it.
T["approval_is_held_in_insert_mode_without_a_recent_key"] = function()
  local set_mode = stub_mode("i")
  local state, controller, opened = held_approval_scene()
  local notices = notify.capture({ min_level = vim.log.levels.INFO, notifications = true })
  controller.present_approval(false, state)
  eq({ opened, state.approval_open, state.dismissed_approval_id }, { {}, false, "typed-over" })
  eq(#notices, 1)
  assert(notices[1].message:find("oe", 1, true), "the notice did not name the reopen key")
  set_mode("n")
  -- Insert mode ended in a buffer that is not the composer.
  vim.api.nvim_exec_autocmds("InsertLeave", { buffer = buffer.scratch() })
  wait_until(function() return #opened == 1 end, "leaving Insert mode did not open the held approval")
end

T["approval_is_held_in_replace_and_command_line_mode"] = function()
  local set_mode = stub_mode("R")
  local state, controller, opened = held_approval_scene()
  controller.present_approval(false, state)
  eq(opened, {})
  set_mode("c")
  vim.api.nvim_exec_autocmds("InsertLeave", {})
  vim.wait(20, function() return #opened > 0 end, 5)
  eq(opened, {})
  set_mode("n")
  vim.api.nvim_exec_autocmds("CmdlineLeave", {})
  wait_until(function() return #opened == 1 end, "leaving Command-line mode did not open the held approval")
end

T["approval_and_rename_each_refresh_one_hint_with_or_without_winbar_commands"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  state.session = { id = "typing", provider = "mock", model = "mock" }
  state.composer_buf = buffer.scratch()
  local receive
  stub(require("forge.client"), "session_events_subscribe", function(callback)
    receive = callback
    return function() end
  end)
  mock_client.record()
  stub(require("forge.views.harness.workspace"), "attach", function() end)
  stub(require("forge.views.harness.prompt_history"), "attach", function() end)
  stub(require("forge.views.harness.session_name"), "rename", function(_, _, _, refresh) refresh() end)
  state.transcript_buf = buffer.scratch()
  controller.attach()
  state.transcript_win = vim.api.nvim_get_current_win()
  local renders = 0
  state.presentation = { transcript = {}, status_view = { render = function() renders = renders + 1 end } }
  for _, commands in ipairs({ true, false }) do
    state.command_set = commands and controller.command_set() or nil
    renders = 0
    state.approval = { { request_id = "typed-over" } }
    receive("provider_event", { kind = "approval_cancelled", data = { request_id = "typed-over" } }, "typing")
    eq(#state.approval, 0)
    eq(renders, 1)
    controller.rename_session("renamed")
    eq(renders, 2)
  end
end

-- The notice that names a held approval outlived the request by its notifier's timeout: a stop
-- cancelled the approval and the notice still said one was waiting. Resolving or cancelling the
-- request withdraws the notice and forgets the held popup in the same event.
T["a_cancelled_held_approval_withdraws_its_notice"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local set_mode = stub_mode("i")
  local state, controller, opened = held_approval_scene()
  local client = require("forge.client")
  local receive
  client.session_events_subscribe = function(callback) receive = callback return function() end end
  quiet_state_read(controller)
  mock_client.record()
  require("forge.views.harness.workspace").attach = function() end
  require("forge.views.harness.prompt_history").attach = function() end
  local notifications = require("forge.infra.notifications")
  local shown, withdrawn = {}, {}
  stub(notifications, "info", function(message, title, id) shown[#shown + 1] = { message = message, id = id } end)
  stub(notifications, "withdraw", function(id) withdrawn[#withdrawn + 1] = id end)
  state.transcript_buf = buffer.scratch()
  controller.attach()
  state.composer_win = vim.api.nvim_get_current_win()
  controller.present_approval(false, state)
  eq(#shown, 1)
  assert(type(shown[1].id) == "string", "the held notice has no identity to withdraw")
  receive("provider_event", { kind = "approval_cancelled", data = { request_id = "typed-over" } }, "typing")
  eq(withdrawn, { shown[1].id })
  eq(controller.holds_question(state), false)
  -- Leaving Insert mode finds no held popup to open.
  set_mode("n")
  vim.api.nvim_exec_autocmds("InsertLeave", {})
  vim.wait(20, function() return #opened > 0 end, 5)
  eq(opened, {})
end

-- A Stop reads as finished at once while the provider may still be answering its interrupt. The
-- host reports an interrupt that is slow as a warning and one that timed out or failed as an
-- error, and those two notifications are all the user sees of the wait.
T["a_slow_stop_interrupt_warns_and_a_timed_out_one_reports_an_error"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local client = require("forge.client")
  local receive
  client.session_events_subscribe = function(callback) receive = callback return function() end end
  quiet_state_read(controller)
  mock_client.record()
  require("forge.views.harness.workspace").attach = function() end
  require("forge.views.harness.prompt_history").attach = function() end
  local notifications = require("forge.infra.notifications")
  local shown = {}
  stub(notifications, "warn", function(message) shown[#shown + 1] = { "warn", message } end)
  stub(notifications, "error", function(message) shown[#shown + 1] = { "error", message } end)
  state.session = { id = "stopped" }
  state.transcript_win = vim.api.nvim_get_current_win()
  state.transcript_buf = buffer.scratch()
  state.composer_buf = buffer.scratch()
  controller.attach()
  local slow = "The provider has not answered the interrupt after 5 seconds."
  local timeout = "Interrupt timeout: the provider did not answer the Stop's interrupt within 20 seconds."
  receive("provider_event", { kind = "error", code = "stop_interrupt_slow", text = slow }, "stopped")
  receive("provider_event", { kind = "error", code = "stop_interrupt_timeout", text = timeout,
    data = { severity = "error" } }, "stopped")
  eq(shown, { { "warn", slow }, { "error", timeout } })
end

-- Held popups share one list, so holding a question keeps the approval held before it, and the
-- approval opens first.
T["held_popups_open_in_order_after_insert_mode"] = function()
  local set_mode = stub_mode("i")
  local state, controller, opened = held_approval_scene()
  local client = require("forge.client")
  local receive
  client.session_events_subscribe = function(callback) receive = callback return function() end end
  quiet_state_read(controller)
  mock_client.record()
  require("forge.views.harness.workspace").attach = function() end
  require("forge.views.harness.prompt_history").attach = function() end
  local questions = require("forge.views.harness.questions")
  questions.open = function() opened[#opened + 1] = "questions" end
  questions.receive = function(target, payload) target.questions = payload end
  state.transcript_buf = buffer.scratch()
  controller.attach()
  state.composer_win = vim.api.nvim_get_current_win()
  controller.present_approval(false, state)
  receive("questions_changed", { revision = 1, questions = { {
    id = "layout", requirement = "required", resolution = { kind = "pending" }, discussion = {},
    content = { revision = 1, header = "Layout", question = "Which layout?", options = {} },
  } } }, "typing")
  eq(opened, {})
  set_mode("n")
  vim.api.nvim_exec_autocmds("InsertLeave", {})
  wait_until(function() return #opened == 2 end, "the held popups did not open")
  eq(opened, { "approval:typed-over", "questions" })
end

-- A question that arrived with focus in the composer waited for `oe` even in Normal mode.
T["question_opens_from_the_composer_in_normal_mode"] = function()
  stub_mode("n")
  local state, controller, opened = held_approval_scene()
  state.approval = {}
  local client = require("forge.client")
  local receive
  client.session_events_subscribe = function(callback) receive = callback return function() end end
  quiet_state_read(controller)
  mock_client.record()
  require("forge.views.harness.workspace").attach = function() end
  require("forge.views.harness.prompt_history").attach = function() end
  local questions = require("forge.views.harness.questions")
  questions.open = function() opened[#opened + 1] = "questions" end
  questions.receive = function(target, payload) target.questions = payload end
  state.transcript_buf = buffer.scratch()
  controller.attach()
  vim.cmd("split")
  state.composer_win = vim.api.nvim_get_current_win()
  receive("questions_changed", { revision = 1, questions = { {
    id = "layout", requirement = "required", resolution = { kind = "pending" }, discussion = {},
    content = { revision = 1, header = "Layout", question = "Which layout?", options = {} },
  } } }, "typing")
  eq(opened, { "questions" })
end

---Start a child Neovim whose Harness view, built by the real layout, holds a question that arrived
---while the user typed in the composer, and leave Insert mode so the question opens. The child
---receives keys through `nvim_input`, which queues a whole burst before Neovim reads any of it, as
---a terminal does; the layout's windows keep their own mode rules on entry.
---@return table child
local function held_question_in_composer_child()
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE", "--noplugin" })
  MiniTest.finally(function() pcall(child.stop) end)
  child.api.nvim_ui_attach(120, 45, { rgb = true })
  child.lua([[
    vim.opt.rtp:prepend(...)
    local config = vim.deepcopy(require("forge.infra.config").options)
    config.harness.provider = "mock"
    require("forge").setup(config)
    local picker = require("forge.views.picker")
    -- The case types as soon as the popup opens; the settle guard is covered by the picker's cases.
    picker.focus_taking_settle_ms = nil
    local client = require("forge.client")
    client.request = function() end
    client.session_events_subscribe = function(callback) _G.receive_session_event = callback return function() end end
    local controller = require("forge.views.harness.controller")
    controller.render, controller.refresh_winbar, controller.attach_transcript =
      function() end, function() end, function() end
    require("forge.views.harness.agent_picker").refresh = function() end
    require("forge.views.harness.workspace").attach = function() end
    require("forge.views.harness.prompt_history").attach = function() end
    local state = require("forge.session").harness
    state.session, state.approval = { id = "typing" }, {}
    state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win =
      require("forge.views.harness.layout").open("typing", "current")
    controller.attach()
    vim.keymap.set("i", "<F2>", function()
      _G.receive_session_event("questions_changed", { revision = 1, questions = { {
        id = "layout", requirement = "required", resolution = { kind = "pending" }, discussion = {},
        content = { revision = 1, header = "Layout", question = "Which layout?", options = {
          { id = "tabs", label = "Tabs", description = "Compact" },
        } },
      } } }, "typing")
    end, { buffer = state.composer_buf })
  ]], { vim.fs.normalize(vim.fn.fnamemodify("nvim", ":p")) })
  child.api.nvim_input("i<F2><Esc>")
  wait_until(function() return child.lua_get([[require("forge.views.picker").is_open("questions")]]) end,
    "leaving Insert mode did not open the held question")
  return child
end

---@param child table
---@return {picker_open: boolean, in_composer: boolean, mode: string, lines: string[]}
local function composer_after_keys(child)
  wait_until(function() return not child.api.nvim_get_mode().blocking end, "the child did not process the keys")
  return child.lua([[
    local state = require("forge.session").harness
    return { picker_open = require("forge.views.picker").is_open(),
      in_composer = vim.api.nvim_get_current_win() == state.composer_win,
      mode = vim.api.nvim_get_mode().mode, lines = vim.api.nvim_buf_get_lines(state.composer_buf, 0, -1, false) }
  ]])
end

-- A held question opens only once the user leaves Insert mode, so where focus is when it opens is
-- not where it interrupted them. Submitting the last answer returns to the composer in Insert
-- mode at once, so keys typed right after the submit key are text in the composer: they neither
-- land in the closing popup's input nor run as Normal-mode commands. Closing the popup enters the
-- transcript and then the composer, and each of them leaves Insert mode on entry, so the keys
-- arrive in one burst that is already queued when the popup closes, as a terminal delivers them.
T["answering_a_held_question_returns_to_insert_mode_in_the_composer"] = function()
  local child = held_question_in_composer_child()
  child.api.nvim_input("<Down><CR>")
  wait_until(function() return child.bo.filetype == "ForgePickerInput" end, "Other… did not open the answer input")
  child.api.nvim_input("One point")
  child.api.nvim_input("<C-s>xy")
  eq(composer_after_keys(child), { picker_open = false, in_composer = true, mode = "i", lines = { "xy" } })
end

T["asking_colors_the_selected_answer_and_input_prompt_green"] = function()
  local child = held_question_in_composer_child()
  child.api.nvim_input("A")
  wait_until(function() return child.bo.filetype == "ForgePickerInput" end, "A did not focus the question input")
  local colors = child.lua([[
    local instance = require("forge.views.picker")._state_for_test()
    vim.cmd("redraw!")
    local range = instance.frame.primary_range[instance.frame.selected_index]
    local line = vim.api.nvim_buf_get_lines(instance.buf, range.first - 1, range.first, false)[1]
    local column = assert(line:find("Tabs", 1, true)) - 1
    local marks = vim.api.nvim_buf_get_extmarks(instance.buf, vim.api.nvim_create_namespace("ForgePicker"),
      { range.first - 1, column }, { range.first - 1, column }, { details = true, overlap = true })
    local prompt = vim.api.nvim_eval_statusline(vim.wo[instance.input_win].statuscolumn,
      { winid = instance.input_win, use_statuscol_lnum = 1, highlights = true })
    return {
      selected = vim.iter(marks):any(function(mark) return mark[4].hl_group == "ForgePickerChosen" end),
      prompt = prompt.str, group = prompt.highlights[1].group,
      color = vim.api.nvim_get_hl(0, { name = "ForgePickerChosen", link = false }).fg,
      expected = tonumber(require("theme.palette").green:sub(2), 16),
    }
  ]])
  eq(colors.prompt, "❯ ")
  eq(colors.group, "ForgePickerChosen")
  eq(colors.color, colors.expected)
  eq(colors.selected, true)
end

T["closing_a_held_question_returns_to_insert_mode_in_the_composer"] = function()
  local child = held_question_in_composer_child()
  child.api.nvim_input("qxy")
  eq(composer_after_keys(child), { picker_open = false, in_composer = true, mode = "i", lines = { "xy" } })
end

T["approval_returns_after_replacement"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local approval = require("forge.views.harness.approval")
  local picker = require("forge.views.picker")
  controller.refresh_winbar = function() end
  local window = vim.api.nvim_get_current_win()
  state.session = { id = "displaced" }
  state.transcript_win = window
  state.approval = { { request_id = "displaced", execution_kind = "managed", targets = { {
    target_id = "command", title = "Run command", detail = "whoami", commands = {},
    choices = { { choice_id = "allow_once", label = "Allow once" }, { choice_id = "deny_once", label = "Deny once" } },
  } } } }
  local requests = mock_client.record()
  controller.present_approval()
  assert(approval.is_open())
  -- No decision starts selected, so an Enter already in flight confirms nothing.
  local instance = picker._state_for_test()
  eq(require("forge.views.picker.state").selected_option(instance.state, instance.spec), nil)
  keymap.invoke("<CR>")
  assert(approval.is_open() and #requests == 0, "an unchosen approval was submitted")
  picker.open({ owner = "late-list", host = { window_list = { window }, control_win = window },
    page_list = { { option_list = { { label = "Late option" } } } } })
  assert(not state.approval_open and state.dismissed_approval_id == nil,
    "replacement by another picker was recorded as a user dismissal")
  picker.close(false)
  wait_until(approval.is_open, "the displaced approval was not presented again")
  keymap.invoke("q")
  assert(not approval.is_open() and state.dismissed_approval_id == "displaced", "q did not dismiss the approval")
end

T["rollback_respects_newer_composer_text"] = function()
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local picker = require("forge.views.picker")
  controller.render, controller.refresh_winbar = function() end, function() end
  local warnings = {}
  require("forge.infra.notifications").warn = function(message) warnings[#warnings + 1] = message end
  local interaction = { id = "exchange", ordinal = 1, state = "complete", disposition = "current", prompt = "Original prompt" }
  client.request = function(request_specification, callback)
    if request_specification.method == "session.active.exchange.recovery" then callback(vim.NIL)
    elseif request_specification.method == "session.exchange.list" then callback({ interaction }) end
  end
  local specs = {}
  picker.open = function(spec) specs[#specs + 1] = spec end
  local completions = {}
  controller.task_transition = function(_, _, completed) completions[#completions + 1] = completed end
  state.session = { id = "rollback" }
  state.capability = { native_conversation_rewind = true }
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
  vim.cmd("split")
  state.composer_win = vim.api.nvim_get_current_win()
  state.composer_buf = buffer.scratch()
  vim.api.nvim_win_set_buf(state.composer_win, state.composer_buf)
  vim.cmd("wincmd p")
  local other_window = vim.api.nvim_get_current_win()
  local function roll_back()
    controller.open_undo_picker()
    specs[#specs].on_confirm({ option = specs[#specs].page_list[1].option_list[1] })
    specs[#specs].on_confirm({ option = { value = "conversation" } })
    return completions[#completions]
  end
  local completed = roll_back()
  buffer.set(state.composer_buf, { "newer typing" })
  completed(true)
  vim.wait(20, function() return false end, 5)
  eq(buffer.line(state.composer_buf, 1), "newer typing")
  eq(#warnings, 1)
  eq(vim.api.nvim_get_current_win(), other_window)
  buffer.set(state.composer_buf, { "" })
  completed = roll_back()
  completed(true)
  vim.wait(20, function() return false end, 5)
  eq(buffer.line(state.composer_buf, 1), "Original prompt")
  eq(vim.api.nvim_get_current_win(), other_window)
end

---Open `/undo` on a short history and record every picker and rollback request it makes.
local function undo_scene(interaction, busy, earlier_exchanges)
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local picker = require("forge.views.picker")
  controller.render, controller.refresh_winbar = function() end, function() end
  local scene = { specs = {}, transitions = {}, warnings = {}, errors = {}, history = {} }
  require("forge.infra.notifications").warn = function(message) scene.warnings[#scene.warnings + 1] = message end
  require("forge.infra.notifications").error = function(message) scene.errors[#scene.errors + 1] = message end
  dofile("nvim/lua/forge/tests/support/stub.lua")(vim.api, "nvim_echo", function(chunks, history)
    if history then scene.history[#scene.history + 1] = chunks[1][1] end
  end)
  client.request = function(request_specification, callback)
    if request_specification.method == "session.active.exchange.recovery" then callback(vim.NIL)
    elseif request_specification.method == "session.exchange.list" then
      local exchanges = vim.list_extend({}, earlier_exchanges or {})
      exchanges[#exchanges + 1] = interaction
      callback(exchanges)
    end
  end
  picker.open = function(spec) scene.specs[#scene.specs + 1] = spec end
  controller.task_transition = function(action, _, completed)
    scene.transitions[#scene.transitions + 1] = { action = action, completed = completed }
  end
  state.session = { id = "undo-scene" }
  state.capability = { native_conversation_rewind = true }
  state.composer_buf = buffer.scratch()
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, busy)
  controller.open_undo_picker()
  scene.state, scene.controller = state, controller
  scene.choose = function(index)
    local spec = scene.specs[1]
    local options = spec.page_list[1].option_list
    spec.on_confirm({ option = options[index or 1] })
  end
  return scene
end

T["fork_at_previews_a_finished_exchange_and_sends_its_final_turn"] = function()
  local controller = require("forge.views.harness.controller")
  local state = require("forge.session").harness
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local requests, specs, preview = {}, {}, {}
  state.session = { id = "source" }
  state.capability = { native_fork = true }
  state.composer_buf = buffer.scratch()
  stub(state, "presentation", { exchange_preview = function()
    return {
      show = function(id, height) preview[#preview + 1] = { id, height } end,
      close = function() preview.closed = true end,
    }
  end })
  stub(require("forge.views.picker"), "open", function(spec) specs[#specs + 1] = spec end)
  local child
  stub(require("forge.views.harness.session_navigation"), "open_fork", function(result) child = result.session.id end)
  stub(require("forge.client"), "request", function(spec, callback)
    if spec.method == "session.active.prompt.history.record" then return end
    requests[#requests + 1] = spec
    if spec.method == "session.fork.turn.list" then
      callback({
        { id = "first", ordinal = 1, turn_id = "turn-2", prompt = "First", elapsed_ms = 2000 },
        { id = "second", ordinal = 2, turn_id = "turn-3", prompt = "Second",
          fork_unavailable = "The selected turn has no recorded provider checkpoint" },
      })
    elseif spec.method == "session.fork" then
      callback({ session = { id = "child" } })
    end
  end)

  buffer.set(state.composer_buf, { "/fork-at" })
  controller.submit()
  eq(requests[1] and requests[1].method, "session.fork.turn.list")
  eq(requests[1].session_id, "source")
  eq(requests[1].params, {})
  eq(#specs, 1)
  local spec = specs[1]
  local page = spec.page_list[1]
  eq(page.title, "Fork at")
  eq(page.selected_index, 1)
  eq(page.option_list[1].columns, { "2s", "—", "First" })
  eq(page.option_list[1].label, "Exchange 1")
  eq(page.option_list[2].disabled_reason, "The selected turn has no recorded provider checkpoint")
  spec.on_change({ option = page.option_list[1], preview_height = 8 })
  eq(preview[1], { "first", 8 })
  spec.on_dispose()
  eq(preview.closed, true)
  eq(#requests, 1)

  buffer.set(state.composer_buf, { "/fork-at" })
  controller.submit()
  spec = specs[2]
  spec.on_confirm({ option = spec.page_list[1].option_list[1] })
  eq(#requests, 3)
  eq(requests[3].method, "session.fork")
  eq(requests[3].params, { session_id = "source", exchange_id = "first", turn_id = "turn-2" })
  eq(#specs, 2)
  eq(child, "child")
end

-- `/undo` during a running turn opens the interaction list; confirming a rollback collects the
-- turn on the host, so the editor neither refuses the command nor discards it.
T["undo_during_a_running_turn_opens_the_interaction_list"] = function()
  local interaction = { id = "exchange", ordinal = 2, state = "running", disposition = "current",
    prompt = "Original prompt", checkpoint_before = "checkpoint" }
  local scene = undo_scene(interaction, true,
    { { id = "retained", ordinal = 1, state = "complete", disposition = "current", prompt = "Kept prompt" } })
  eq(scene.warnings, {})
  eq(#scene.specs, 1)
  scene.choose(2)
  eq(#scene.specs, 2)
  eq(scene.specs[2].page_list[1].title, "Roll back after Exchange 1")
  local scope = scene.specs[2].page_list[1].option_list
  eq(vim.tbl_map(function(option) return option.label end, scope),
    { "Cancel", "Conversation only", "Conversation and files" })
  assert(scope[2].detail:find("Stops the running turn", 1, true), scope[2].detail)
  scene.specs[2].on_confirm({ option = { value = "conversation" } })
  eq(#scene.transitions, 1)
  eq(scene.transitions[1].action.rollback.exchange_id, "exchange")
end

-- A `/undo` the host refuses before any list opens, or one the provider cannot perform, leaves its
-- text in the composer, so the user loses nothing; one whose list opens clears it.
T["refused_undo_keeps_its_text_in_the_composer"] = function()
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local picker = require("forge.views.picker")
  controller.render, controller.refresh_winbar = function() end, function() end
  local errors, warnings, opened = {}, {}, {}
  require("forge.infra.notifications").error = function(message) errors[#errors + 1] = message end
  require("forge.infra.notifications").warn = function(message) warnings[#warnings + 1] = message end
  dofile("nvim/lua/forge/tests/support/stub.lua")(vim.api, "nvim_echo", function() end)
  picker.open = function(spec) opened[#opened + 1] = spec end
  local recovery_failure = "This operation requires a settled session"
  client.request = function(request_specification, callback)
    if request_specification.method == "session.active.exchange.recovery" then callback(nil, recovery_failure)
    elseif request_specification.method == "session.exchange.list" then
      callback({ { id = "exchange", ordinal = 1, state = "complete", disposition = "current", prompt = "Earlier" } })
    end
  end
  state.session = { id = "refused-undo", model = "test" }
  state.capability = { native_conversation_rewind = true }
  state.composer_buf = buffer.scratch()
  buffer.set(state.composer_buf, { "/undo" })
  controller.submit()
  eq(buffer.line(state.composer_buf, 1), "/undo")
  eq(#errors, 1)
  eq(#opened, 0)

  state.capability = { native_conversation_rewind = false }
  recovery_failure = nil
  controller.submit()
  eq(buffer.line(state.composer_buf, 1), "/undo")
  eq(#warnings, 1)

  state.capability = { native_conversation_rewind = true }
  controller.submit()
  eq(#opened, 1)
  eq(buffer.line(state.composer_buf, 1), "")
end

-- From confirmation until the host answers, the status says a rollback is in progress and a paused
-- queue keeps its heading, although the owner reads busy while it rolls back.
T["confirmed_rollback_shows_progress_and_keeps_the_paused_queue_heading"] = function()
  local interaction = { id = "exchange", ordinal = 1, state = "complete", disposition = "current", prompt = "Prompt" }
  local scene = undo_scene(interaction, false)
  local health = require("forge.views.harness.health")
  local state, controller = scene.state, scene.controller
  state.input, state.queue = { suspended = true }, { { text = "queued follow-up" } }
  local paused_hint = controller.paused_queue_hint(state)
  assert(paused_hint, "the paused queue has no heading hint before the rollback")
  eq(health.notice(state), nil)
  scene.choose()
  scene.specs[2].on_confirm({ option = { value = "conversation" } })
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, true)
  local notice = health.notice(state)
  assert(notice and notice.animated and notice.text:find("Rolling back", 1, true), vim.inspect(notice))
  eq(controller.paused_queue_hint(state), paused_hint)
  scene.transitions[1].completed(true)
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
  eq(health.notice(state), nil)
end

-- A files preview is computed after the host collects the running turn, so the scope says that it
-- stops the turn, and the preview's Cancel says the turn has already stopped and nothing changes.
T["restore_preview_cancel_says_the_running_turn_already_stopped"] = function()
  local interaction = { id = "exchange", ordinal = 2, state = "complete", disposition = "current",
    prompt = "Prompt", checkpoint_before = "checkpoint" }
  local scene = undo_scene(interaction, true,
    { { id = "retained", ordinal = 1, state = "complete", disposition = "current", prompt = "Kept prompt" } })
  require("forge.client").request = function(request_specification, callback)
    if request_specification.method == "session.active.exchange.rollback.prepare" then
      eq(request_specification.params, { exchange_id = "exchange", latest_exchange_id = "exchange" })
      callback({ preview_id = "preview", files = 2, warning_count = 0, warnings = {} })
    end
  end
  scene.choose(2)
  local files_scope = scene.specs[2].page_list[1].option_list[3]
  assert(files_scope.detail:find("Stops the running turn to preview the files", 1, true), files_scope.detail)
  scene.specs[2].on_confirm({ option = { value = "workspace" } })
  local cancel = scene.specs[3].page_list[1].option_list[1]
  eq(cancel.label, "Cancel")
  assert((cancel.detail or ""):find("already stopped", 1, true), tostring(cancel.detail))
  scene.specs[3].on_confirm({ option = { value = "cancel" } })
  eq(#scene.transitions, 0)
end

-- The restore preview counts files in the singular for one file.
T["restore_preview_names_one_file_in_the_singular"] = function()
  local interaction = { id = "exchange", ordinal = 1, state = "complete", disposition = "current",
    prompt = "Prompt", checkpoint_before = "checkpoint" }
  local scene = undo_scene(interaction, false)
  require("forge.client").request = function(request_specification, callback)
    if request_specification.method == "session.active.exchange.rollback.prepare" then
      callback({ preview_id = "preview", files = 1, warning_count = 0, warnings = {} })
    end
  end
  scene.choose()
  scene.specs[2].on_confirm({ option = { value = "workspace" } })
  local subtitle = scene.specs[3].page_list[1].subtitle
  assert(subtitle:find("^1 file will be restored%."), subtitle)
end

-- A paused goal parks its newest exchange with its output, so it remains available to preview.
T["undo_lists_the_parked_exchange_of_a_paused_goal"] = function()
  local interaction = { id = "parked", ordinal = 3, state = "running", paused = true, disposition = "current",
    prompt = "Goal resumed", checkpoint_before = "checkpoint", elapsed_ms = 3250 }
  local scene = undo_scene(interaction, false)
  local page = scene.specs[1].page_list[1]
  eq(vim.tbl_map(function(option) return option.id end, page.option_list), { "before-first-exchange", "parked" })
  eq(page.selected_index, 2)
  eq(page.option_list[1].key, nil)
  eq(page.option_list[2].key, nil)
  eq(page.title, "Undo")
  eq(page.column_headers, { "Time", "Edits", "Details" })
  eq(page.option_list[2].columns, { "3s", "—", "Goal resumed" })
  eq(page.option_list[2].disabled_reason, "There are no later exchanges to roll back")
end

T["undo_summarizes_captured_edits"] = function()
  local retained = { id = "first", ordinal = 1, state = "complete", disposition = "current",
    prompt = "Rename the plugin", elapsed_ms = 3250, edits = { file_count = 2, additions = 3, deletions = 3 } }
  local unchanged = { id = "second", ordinal = 2, state = "complete", disposition = "current",
    prompt = "Check the rename", elapsed_ms = 1700, edits = { file_count = 0, additions = 0, deletions = 0 } }
  local latest = { id = "third", ordinal = 3, state = "complete", disposition = "current",
    prompt = "Update plugin references", elapsed_ms = 4000, edits = { file_count = 18, additions = 54, deletions = 27 } }
  local scene = undo_scene(latest, false, { retained, unchanged })
  local page = scene.specs[1].page_list[1]
  eq(page.option_list[2].columns, { "3s", " 2 · +3  −3", "Rename the plugin" })
  eq(page.option_list[3].columns, { "1s", "", "Check the rename" })
  eq(page.option_list[4].columns, { "4s", "18 · +54 −27", "Update plugin references" })

  local frame = require("forge.views.picker.layout").build(page, page.selected_index, 80)
  local buf = buffer.scratch()
  require("forge.views.picker.render").apply(buf, frame)
  local namespace = vim.api.nvim_get_namespaces().ForgePicker
  local colored_counts = {}
  local italic_durations = {}
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(buf, namespace, 0, -1, { details = true })) do
    local group = mark[4].hl_group
    if group == "ForgeAddRange" or group == "ForgeDeleteRange" then
      colored_counts[#colored_counts + 1] = { group, frame.lines[mark[2] + 1]:sub(mark[3] + 1, mark[4].end_col) }
    elseif group == "ForgePickerDuration" then
      italic_durations[#italic_durations + 1] = frame.lines[mark[2] + 1]:sub(mark[3] + 1, mark[4].end_col)
    end
  end
  eq(italic_durations, { "3s", "1s", "4s" })
  eq(colored_counts, {
    { "ForgeAddRange", "+3" }, { "ForgeDeleteRange", "−3" },
    { "ForgeAddRange", "+54" }, { "ForgeDeleteRange", "−27" },
  })
end

-- A restore the host reports as still applying is a rollback in progress, not one to recover.
T["undo_refuses_while_the_host_reports_a_restore_applying"] = function()
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local picker = require("forge.views.picker")
  local warnings, opened, methods = {}, {}, {}
  require("forge.infra.notifications").warn = function(message) warnings[#warnings + 1] = message end
  picker.open = function(spec) opened[#opened + 1] = spec end
  client.request = function(request_specification, callback)
    methods[#methods + 1] = request_specification.method
    if request_specification.method == "session.active.exchange.recovery" then
      callback({ pending = false, applying = true, applied = 0, files = 1 })
    end
  end
  state.session = { id = "restore-applying", model = "test" }
  state.capability = { native_conversation_rewind = true }
  local refused = 0
  controller.open_undo_picker(function() refused = refused + 1 end)
  eq(methods, { "session.active.exchange.recovery" })
  eq(#opened, 0)
  eq(refused, 1)
  eq(warnings, { "A rollback is already in progress" })
end

-- A rollback the host cannot perform says so on its option, and choosing it reports the reason,
-- kept in message history, without offering a scope to confirm.
T["undo_names_an_unavailable_rollback_before_confirmation"] = function()
  local reason = "Conversation rollback is unsupported here: Claude Code can rewind only to the end of an earlier interaction"
  local interaction = { id = "second", ordinal = 2, state = "complete", disposition = "current",
    prompt = "Second prompt", checkpoint_before = "checkpoint", rollback_unavailable = reason }
  local scene = undo_scene(interaction, false,
    { { id = "first", ordinal = 1, state = "complete", disposition = "current", prompt = "First prompt" } })
  local option = scene.specs[1].page_list[1].option_list[2]
  assert(option.label:find("unavailable", 1, true), option.label)
  eq(option.columns, { "—", "—", reason .. " · First prompt" })
  scene.choose(2)
  eq(#scene.specs, 1)
  eq(scene.errors, { reason })
  eq(#scene.history, 1)
  assert(scene.history[1]:find(reason, 1, true), scene.history[1])
end

-- Rolling back the exchange a `/goal` started returns the command the host names, as typed, to
-- the composer.
T["rolled_back_goal_start_returns_its_command_to_the_composer"] = function()
  local interaction = { id = "goal", ordinal = 2, state = "complete", disposition = "current",
    prompt = "Goal started", checkpoint_before = "checkpoint",
    task_command = "/goal Add a test for every export",
    opening = { kind = "task_started", start = { kind = "goal", title = "Add a test for every export" } } }
  local scene = undo_scene(interaction, false)
  scene.choose()
  scene.specs[2].on_confirm({ option = { value = "conversation" } })
  scene.transitions[1].completed(true)
  vim.wait(20, function() return false end, 5)
  eq(buffer.line(scene.state.composer_buf, 1), "/goal Add a test for every export")
  eq(scene.controller.rolled_back_prompt({ prompt = "Goal continued",
    opening = { kind = "task_continuation", reason = "The active task requires another turn" } }), nil)
end

-- A plan start's title is only the first line of its request, so the composer receives the
-- `/plan <request>` command the host names for it.
T["rolled_back_plan_start_returns_its_request_to_the_composer"] = function()
  local interaction = { id = "plan", ordinal = 2, state = "cancelled", disposition = "current",
    prompt = "Plan started", checkpoint_before = "checkpoint",
    task_command = "/plan Add moneyHalve",
    opening = { kind = "task_started", start = { kind = "plan", title = "Add moneyHalve" } } }
  local scene = undo_scene(interaction, false)
  scene.choose()
  scene.specs[2].on_confirm({ option = { value = "conversation" } })
  scene.transitions[1].completed(true)
  vim.wait(20, function() return false end, 5)
  eq(buffer.line(scene.state.composer_buf, 1), "/plan Add moneyHalve")
end

T["select_agent_reverts_on_failure"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  controller.render = function() end
  state.agent = { run = { { id = "child", definition = "explorer" } }, exchange = {} }
  local settle
  state.presentation = { select_agent = function(_, callback) settle = callback end }
  controller.select_agent("child")
  eq(state.selected_agent_run_id, "child")
  settle("timeline unavailable")
  eq(state.selected_agent_run_id, nil)
  controller.select_agent("child")
  settle(nil)
  eq(state.selected_agent_run_id, "child")
end

T["saved_child_link_targets_the_exact_exchange"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  controller.render = function() end
  state.transcript_buf = vim.api.nvim_get_current_buf()
  local selection, settle
  state.presentation = {
    activate = function(callback)
      callback({ kind = "agent_exchange", session_id = "saved-child", exchange_id = "9007199254740993" }, {})
    end,
    open_output = function() return false end,
    select_agent = function(id, callback, navigation, exchange_id)
      selection, settle = { id, navigation, exchange_id }, callback
    end,
  }
  controller.open_timeline_entry()
  eq(selection, { "saved-child", "follow", "9007199254740993" })
  eq(state.selected_agent_run_id, "saved-child")
  eq(state.selected_agent_exchange_id, "9007199254740993")
  settle("The selected child exchange is unavailable")
  eq(state.selected_agent_run_id, nil)
  eq(state.selected_agent_exchange_id, nil)
end

T["with_state_restores_after_failure"] = function()
  local session = require("forge.session")
  local controller = require("forge.views.harness.controller")
  local selected, background = session.harness, session.new_harness_state()
  MiniTest.expect.error(function()
    controller.with_state(background, function()
      assert(session.harness == background)
      error("render failed")
    end)
  end, "render failed")
  assert(session.harness == selected, "a failed background render left its state active")
end

-- A session switch can complete while a render scoped to the switched-in session runs, and it
-- selects that session for the user. Restoring the state that was active before the scope then
-- undid the selection, and the next submit acted on the session the user had left.
T["with_state_keeps_a_selection_made_inside_the_scope"] = function()
  local session = require("forge.session")
  local controller = require("forge.views.harness.controller")
  local previous, chosen = session.harness, session.new_harness_state()
  session.select_harness(previous)
  controller.with_state(chosen, function() session.select_harness(chosen) end)
  eq({ session.harness == chosen, session.selected_harness() == chosen }, { true, true })
  local background = session.new_harness_state()
  controller.with_state(background, function()
    session.select_harness(previous)
    session.activate_harness(background)
  end)
  eq({ session.harness == previous, session.selected_harness() == previous }, { true, true })
end

T["clarification_settles_on_failed_read"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local input = require("forge.views.harness.input_state")
  local question = require("forge.views.harness.plan_question")
  quiet_state_read(controller)
  require("forge.views.harness.prompt_history").record = function() end
  dofile("nvim/lua/forge/tests/support/stub.lua")(vim, "defer_fn", function() end)
  notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local requests = mock_client.record()
  local host
  question.open = function(_, value) host = value end
  state.session = { id = "clarification" }
  state.transcript_win = vim.api.nvim_get_current_win()
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
  input.attach(state, function() end)
  requests[#requests].callback({ revision = 0, suspended = false, messages = {} })
  state.active_elicitation = { owner = "plan", plan_id = "plan", elicitation = { revision = 1, current_index = 0, answer = {},
    question_set = { id = "set", questions = { { id = "scope", question = "Scope?", options = {} } } } } }
  controller.present_plan_question(true)
  host.ask({ question_id = "scope", text = "What does scope cover?" })
  assert(state.question_clarification, "the clarification did not suppress the question")
  local submit = requests[#requests]
  eq(submit.spec.method, "session.active.input.apply")
  submit.callback({ operation_id = submit.spec.params.id, revision = 1, suspended = false, upsert = {}, removed = {} })
  local read = requests[#requests]
  eq(read.spec.method, "session.active.state.get")
  read.callback(nil, "host stopped")
  eq(state.question_clarification, nil)
end

-- `/btw <question>` forks the current session as an aside and sends the question to the fork, not
-- to the session the user typed it in.
T["btw_forks_an_aside_and_sends_its_question"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local navigation = require("forge.views.harness.session_navigation")
  stub(require("forge.views.harness.prompt_history"), "record", function() end)
  local warnings = notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  state.session = { id = "origin", name = "main" }
  state.capability = { native_fork = true }
  state.composer_buf = buffer.scratch()
  state.composer_win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(state.composer_win, state.composer_buf)
  -- A view binds its input to a session when the fork result opens it; a view that failed to
  -- open never does.
  local aside_state, tab_open = nil, true
  stub(navigation, "open_fork", function(result)
    aside_state = { input = { session_id = tab_open and result.session.id or nil } }
    return aside_state
  end)
  local submitted = {}
  stub(require("forge.views.harness.input_state"), "submit", function(target_state, text, attachments, intent)
    submitted[#submitted + 1] = { state = target_state, text = text, attachments = attachments, intent = intent }
  end)
  local requests = mock_client.record()

  buffer.set(state.composer_buf, { "/btw why did the build fail?" })
  controller.submit()
  eq(#requests, 1)
  eq(requests[1].spec.method, "session.fork")
  eq(requests[1].spec.session_id, "origin")
  eq(requests[1].spec.params, { session_id = "origin", aside = true })
  eq(buffer.line(state.composer_buf, 1), "")
  eq(submitted, {})
  eq(aside_state, nil)
  requests[1].callback({ session = { id = "aside" } })
  eq(submitted, { { state = aside_state, text = "why did the build fail?", attachments = {}, intent = "auto" } })
  eq(warnings, {})

  -- The fork's view did not bind to its session: no view can queue the question, so the user is told.
  tab_open = false
  buffer.set(state.composer_buf, { "/btw and the tests?" })
  controller.submit()
  requests[2].callback({ session = { id = "aside-closed" } })
  eq(#submitted, 1)
  eq(#warnings, 1)
  assert(warnings[1].message:find("and the tests?", 1, true), warnings[1].message)

  -- A bare command asks nothing, so it forks nothing and returns to the composer for the question.
  buffer.set(state.composer_buf, { "/btw" })
  controller.submit()
  eq(#requests, 2)
  eq(buffer.line(state.composer_buf, 1), "/btw")
  eq(#warnings, 2)

  -- An ordinary fork is not an aside and sends nothing on the user's behalf.
  tab_open = true
  buffer.set(state.composer_buf, { "/fork" })
  controller.submit()
  eq(requests[3].spec.params, { session_id = "origin" })
  requests[3].callback({ session = { id = "plain-fork" } })
  eq(#submitted, 1)
end

T["reopen_question_reads_a_question_the_editor_never_received"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local notices = notify.capture({ notifications = true })
  state.session, state.status, state.approval = { id = "accepting" }, { kind = "awaiting_input" }, {}
  state.questions, state.active_elicitation = nil, nil
  local presented = 0
  stub(controller, "present_plan_question", function() presented = presented + 1 end)
  stub(controller, "synchronize_state", function(callback)
    state.active_elicitation = { owner = "plan_acceptance", elicitation = { question_set = { questions = { {} } } } }
    callback({ session = state.session })
  end)
  controller.reopen_question()
  eq(presented, 1)
  notices:assert_none()
end

-- Automatic plan acceptance asks for the execution settings while its command applies, when the
-- session's activity reads busy, so the question arrives at a moment it cannot open. The question
-- is held, not dropped: once the session settles it opens, or, while the user types, waits for
-- them to leave Insert mode like any other held popup.
T["question_raised_while_busy_opens_when_the_session_settles"] = function()
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  mock_client.record()
  local receive
  client.session_events_subscribe = function(callback) receive = callback return function() end end
  quiet_state_read(controller)
  require("forge.views.harness.workspace").attach = function() end
  require("forge.views.harness.prompt_history").attach = function() end
  local presented = {}
  stub(require("forge.views.harness.plan_question"), "open", function(elicitation)
    presented[#presented + 1] = elicitation.question_set.id
  end)
  state.session = { id = "accepting", provider = "mock" }
  state.runtime_epoch, state.status, state.approval = "current-epoch", { kind = "awaiting_plan_review" }, {}
  state.composer_buf, state.transcript_buf = buffer.scratch(), buffer.scratch()
  state.transcript_win = vim.api.nvim_get_current_win()
  controller.attach()
  receive("activity_changed", { runtime_epoch = "current-epoch", activity = { revision = 1, phase = "working" } }, "accepting")
  receive("question", { owner = "plan_acceptance", plan_id = "plan", elicitation = { revision = 1, current_index = 0,
    answer = {}, question_set = { id = "execution", questions = { { id = "approval", question = "Approval?", options = {} } } } } },
    "accepting")
  vim.wait(20, function() return #presented > 0 end, 5)
  eq(presented, {})
  receive("activity_changed", { runtime_epoch = "current-epoch", activity = { revision = 2, phase = "idle" } }, "accepting")
  wait_until(function() return #presented == 1 end, "the question raised while busy did not open once the session settled")
  eq(presented, { "execution" })
end

-- A question that arrives while the session's view has no window, such as in another tab, stays
-- unpresented; entering the view's window later opens it.
T["question_deferred_for_lack_of_a_window_opens_when_the_view_regains_focus"] = function()
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  mock_client.record()
  local receive
  client.session_events_subscribe = function(callback) receive = callback return function() end end
  quiet_state_read(controller)
  require("forge.views.harness.workspace").attach = function() end
  require("forge.views.harness.prompt_history").attach = function() end
  local presented = {}
  stub(require("forge.views.harness.plan_question"), "open", function(elicitation)
    presented[#presented + 1] = elicitation.question_set.id
  end)
  state.session = { id = "accepting", provider = "mock" }
  state.runtime_epoch, state.status, state.approval = "current-epoch", { kind = "awaiting_input" }, {}
  state.composer_buf, state.transcript_buf = buffer.scratch(), buffer.scratch()
  state.transcript_win, state.composer_win = nil, nil
  controller.attach()
  receive("question", { owner = "plan_review", plan_id = "plan", elicitation = { revision = 1, current_index = 0,
    answer = {}, question_set = { id = "execution", questions = { { id = "approval", question = "Approval?", options = {} } } } } },
    "accepting")
  vim.wait(20, function() return #presented > 0 end, 5)
  eq(presented, {})
  state.transcript_win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(state.transcript_win, state.transcript_buf)
  wait_until(function() return #presented == 1 end, "the deferred question did not open when its view regained focus")
  eq(presented, { "execution" })
end

-- `/task resume` on a plan that waits for acceptance answers is not an error to report: it opens
-- the pending question.
T["resume_of_a_plan_awaiting_answers_opens_the_question"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local requests = mock_client.record()
  local notices = notify.capture({ notifications = true })
  state.session, state.status, state.approval = { id = "accepting" }, { kind = "awaiting_input" }, {}
  state.composer_buf = buffer.scratch()
  state.active_elicitation = { owner = "plan_review", plan_id = "plan",
    elicitation = { question_set = { id = "execution", questions = { {} } } } }
  local presented = 0
  stub(controller, "present_plan_question", function() presented = presented + 1 end)
  controller.task_transition({ action = "resume" })
  requests[#requests].callback(nil, "the plan is waiting for your answers", { code = "task_awaiting_answer" })
  eq(presented, 1)
  eq(notices:messages(), { "the plan is waiting for your answers" })
  eq(notices[1].level ~= vim.log.levels.ERROR, true)
end

T["document_change_awaiting_an_unheld_question_reads_state"] = function()
  local client = require("forge.client")
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local requests = mock_client.record()
  local receive
  client.session_events_subscribe = function(callback) receive = callback return function() end end
  quiet_state_read(controller)
  require("forge.views.harness.workspace").attach = function() end
  require("forge.views.harness.prompt_history").attach = function() end
  state.session = { id = "reviewing", provider = "mock" }
  state.runtime_epoch, state.status, state.approval = "current-epoch", { kind = "awaiting_plan_review" }, {}
  state.composer_buf, state.transcript_buf = buffer.scratch(), buffer.scratch()
  controller.attach()
  local count = #requests
  receive("document_changed", { session_id = "reviewing", revision = 7, status = { kind = "awaiting_input" } }, "reviewing")
  eq(#requests, count + 1)
  eq(requests[#requests].spec.method, "session.active.state.get")
end

T["artifacts_command_browses_previous_plans_while_review_is_pending"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local requests = mock_client.record()
  local notices = notify.capture({ notifications = true })
  state.session, state.status = { id = "reviewing" }, { kind = "awaiting_plan_review" }
  state.composer_buf = buffer.scratch()
  state.active_plan = { id = "current-plan", title = "Current plan", state = "awaiting_review" }
  state.artifact = { { id = "older-plan", title = "Previous plan", state = "accepted" }, state.active_plan }
  state.presentation = { status_action = function() error("opened the active review instead of the artifact list") end }
  local picker
  require("forge.views.picker").open = function(spec) picker = spec end

  buffer.set(state.composer_buf, { "/artifacts extra" })
  controller.submit()
  eq(buffer.text(state.composer_buf), "/artifacts extra")
  eq(#notices, 1)
  eq(picker, nil)
  eq(#requests, 0)

  buffer.set(state.composer_buf, { "/artifacts" })
  controller.submit()
  eq(buffer.text(state.composer_buf), "")
  eq(#requests, 0)
  local page = picker.page_list[1]
  eq(page.title, "Select Artifact")
  eq(vim.tbl_map(function(option) return option.label end, page.option_list), { "Current plan", "Previous plan" })
  picker.on_confirm({ option = page.option_list[2] })
  eq(#requests, 1)
  eq(requests[1].spec.method, "session.plan.get")
  eq(requests[1].spec.params.plan_id, "older-plan")
end

T["artifact_picker_opens_a_paused_plan_awaiting_review"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local requests = mock_client.record()
  state.session, state.status = { id = "restarted" }, { kind = "paused" }
  state.active_plan = { id = "plan-1", state = "awaiting_review" }
  state.artifact = { { id = "plan-1", state = "awaiting_review" }, { id = "plan-0", state = "accepted" } }
  controller.open_artifact_picker()
  eq(#requests, 1)
  eq(requests[1].spec.method, "session.plan.get")
  eq(requests[1].spec.params.plan_id, "plan-1")
end

T["artifact_still_drafting_reports_info"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local requests = mock_client.record()
  local notices = notify.capture({ notifications = true })
  state.session = { id = "drafting" }
  controller.open_artifact(state, { id = "plan-2", state = "generating" })
  eq(#requests, 0)
  eq(#notices, 1)
  eq(notices[1].level, vim.log.levels.INFO)
end


---Point the winbar of the current window at `state` and return a reader of its text.
local function winbar_reader(state, controller, session_fields)
  local header = ""
  require("forge.shared.keymaps").apply_view_winbar = function(_, _, _, _, segments)
    header = table.concat(vim.tbl_map(function(segment) return segment.text end, segments))
  end
  state.command_set = controller.command_set()
  state.transcript_win = vim.api.nvim_get_current_win()
  state.host_error, state.sync_error, state.connection_error = nil, nil, nil
  state.session = vim.tbl_extend("force", { id = "marker", provider = "fixture_alpha", model = "test",
    resolved_model = "test", effort = "medium" }, session_fields or {})
  state.runtime_epoch = "epoch"
  return function()
    controller.refresh_winbar()
    return header
  end
end

-- A `/model` entry queued behind a running turn applies only at its hand-off, so the winbar names
-- the queued selection with one trailing `*` from the moment it is queued until the host applies it.
T["queued_model_change_shows_marker_until_it_applies"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local header = winbar_reader(state, controller)
  state.activity = { revision = 1, phase = "working" }
  state.status = { kind = "working", activity = "responding", duration_ms = 0 }
  state.queue = { { id = "queued-model", text = "", config = { model = "test", effort = "high" } } }
  assert(header():find("test high*", 1, true), header())
  state.queue, state.pending_handoff = {}, { { id = "queued-model", text = "", config = { model = "test", effort = "high" } } }
  assert(header():find("test high*", 1, true), header())
  state.pending_handoff = {}
  state.session.effort = "high"
  local applied = header()
  assert(applied:find("test high", 1, true) and not applied:find("*", 1, true), applied)
end

-- A thinking change made during a turn waits for the owner to stop and restart that turn, so the
-- winbar shows the requested level with `*` until the host answers; an idle change shows none.
T["configuration_during_a_turn_shows_marker_until_applied"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local header = winbar_reader(state, controller)
  local requests = mock_client.record()
  controller.render = function() end
  state.activity = { revision = 1, phase = "working" }
  state.status = { kind = "working", activity = "responding", duration_ms = 0 }
  controller.configure({ effort = "high" })
  controller.configure({ effort = "low" })
  -- The second change waits unsent behind the first and leaves once that one answers.
  eq(#requests, 1)
  assert(header():find("test low*", 1, true), header())
  state.session.effort = "high"
  requests[1].callback({})
  eq(#requests, 2)
  eq(requests[2].spec.params, { effort = "low" })
  assert(header():find("test low*", 1, true), header())
  state.session.effort = "low"
  requests[2].callback({})
  local applied = header()
  assert(applied:find("test low", 1, true) and not applied:find("*", 1, true), applied)

  state.activity = { revision = 2, phase = "idle" }
  state.status = { kind = "idle" }
  controller.configure({ effort = "high" })
  local idle = header()
  assert(idle:find("test high", 1, true) and not idle:find("*", 1, true), idle)
  requests[3].callback(nil, "rejected")
  local rejected = header()
  assert(rejected:find("test low", 1, true) and not rejected:find("*", 1, true), rejected)
end

-- An idle session applies a thinking change in a second or two while the host validates it against
-- the provider's model list, and its owner reads `working` meanwhile. Each key press while idle drew
-- the level with `*` for that time, though no turn held it back. The winbar shows the chosen level
-- at once and keeps the marker for changes that wait behind a turn.
T["idle_configuration_shows_the_chosen_level_without_marker"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local header = winbar_reader(state, controller)
  local requests = mock_client.record()
  controller.render = function() end
  state.activity = { revision = 1, phase = "idle" }
  state.status = { kind = "idle" }
  controller.configure({ effort = "high" })
  -- The host is applying the first change; no turn runs.
  state.activity = { revision = 2, phase = "working" }
  controller.configure({ effort = "xhigh" })
  eq(#requests, 1)
  local pending = header()
  assert(pending:find("test xhigh", 1, true) and not pending:find("*", 1, true), pending)
  state.session.effort = "high"
  requests[1].callback({})
  eq(#requests, 2)
  state.session.effort = "xhigh"
  requests[2].callback({})
  local applied = header()
  assert(applied:find("test xhigh", 1, true) and not applied:find("*", 1, true), applied)
end

-- A rejected change never applies, so its marker and its requested value leave with the answer.
T["rejected_configuration_during_a_turn_clears_its_marker"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local header = winbar_reader(state, controller)
  local requests = mock_client.record()
  controller.render = function() end
  require("forge.infra.notifications").error = function() end
  state.activity = { revision = 1, phase = "working" }
  state.status = { kind = "working", activity = "responding", duration_ms = 0 }
  controller.configure({ effort = "high" })
  assert(header():find("test high*", 1, true), header())
  requests[1].callback(nil, "rejected")
  local settled = header()
  assert(settled:find("test medium", 1, true) and not settled:find("test medium*", 1, true), settled)
end

-- A child's view names the child: the profile chooses its provider, model, and thinking level
-- independently of the root, and the winbar showed the root's model beside the child's profile
-- (`Haiku 5.5 default · code-explorer` for a `codex · gpt-6-luna` child).
T["child_view_winbar_names_the_child_provider_and_model"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local header = ""
  require("forge.shared.keymaps").apply_view_winbar = function(_, _, _, _, segments)
    header = table.concat(vim.tbl_map(function(segment) return segment.text end, segments))
  end
  state.command_set = controller.command_set()
  state.transcript_win = vim.api.nvim_get_current_win()
  state.host_error, state.sync_error, state.connection_error = nil, nil, nil
  state.session = { id = "child-winbar", provider = "claude", model = "haiku-5.5", resolved_model = "haiku-5.5",
    model_label = "Haiku 5.5" }
  state.runtime_epoch = "epoch"
  state.agent = { run = { {
    id = "child", definition = "code-explorer", task_name = "code-explorer-4",
    selection = { provider = "codex", model = "gpt-6-luna", reasoning_effort = "low", service_tier = "standard" },
  } }, summary = {} }
  controller.refresh_winbar()
  assert(header:find("Haiku 5.5", 1, true), header)
  state.selected_agent_run_id = "child"
  controller.refresh_winbar()
  assert(header:find("codex · gpt-6-luna low", 1, true), header)
  assert(header:find("code-explorer-4", 1, true), header)
  assert(not header:find("Haiku 5.5", 1, true), header)
end

T["closing_a_plan_acceptance_question_leaves_it_reopenable"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local picker = require("forge.views.picker")
  quiet_state_read(controller)
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
  local notices = notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  local requests = mock_client.record()
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win =
    require("forge.views.harness.layout").open("question-interrupt")
  MiniTest.finally(function() pcall(require("forge.views.harness.workspace").release, state) end)
  state.session = { id = "question-interrupt", provider = "mock", model = "mock" }
  state.status = { kind = "awaiting_input" }
  state.questions = { revision = 3, questions = { { id = "earlier", requirement = "required",
    resolution = { kind = "answered" }, content = { revision = 1, header = "Negative amounts",
      question = "Reject negative amounts?", options = {} } } } }
  local question = { id = "review-execution-mode:plan", header = "Tool approval", question = "Which mode?",
    allow_freeform = false, options = { { label = "ask" }, { label = "allow" } } }
  local function pending(answer)
    return { owner = "plan_review", plan_id = "plan", elicitation = { revision = 1, answer_revision = #answer,
      current_index = #answer, answer = answer, question_set = { id = "execution", questions = { question } } } }
  end
  state.active_elicitation = pending({})
  vim.api.nvim_set_current_win(state.composer_win)
  controller.present_plan_question(true)
  assert(picker.is_open("plan_question"), "the question did not open")
  eq(keymap.find("<C-c>", { buffer = picker._state_for_test().buf }), nil)
  keymap.invoke("<Esc>", { buffer = picker._state_for_test().buf })
  assert(not picker.is_open(), "Esc left the question popup open")
  for _, request in ipairs(requests) do
    assert(request.spec.method ~= "session.active.turn.cancel", "closing the picker interrupted the turn")
  end
  assert(state.active_elicitation and state.active_elicitation.elicitation, "closing the picker discarded the pending question")
  vim.api.nvim_set_current_win(state.composer_win)
  controller.reopen_question()
  assert(picker.is_open("plan_question"), "oe did not reopen the pending question")
  local picker_buf = picker._state_for_test().buf
  keymap.invoke("<Down>", { buffer = picker_buf })
  keymap.invoke("<CR>", { buffer = picker_buf })
  local answer = requests[#requests]
  eq(answer.spec.method, "session.active.question.answer")
  eq(answer.spec.params.response, { kind = "selected", option = "allow" })
  eq(picker.is_open(), false)
  answer.callback({ active_elicitation = pending({ { question_id = question.id, source = "user",
    response = { kind = "selected", option = "allow" } } }) })
  eq(requests[#requests].spec.method, "session.active.question.continue")
  notices:assert_none()
  state.active_elicitation = nil
  eq(controller.holds_question(state), false)
end

return T
