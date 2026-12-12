-- Unit tests for `forge.views.harness` (init.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["open_uses_new_tab_on_first_launch"] = function()
  local session = require("forge.session")
  local client = require("forge.client")
  local controller = require("forge.views.harness.controller")
  local state = session.harness
  local tab = vim.api.nvim_get_current_tabpage()
  local tab_count = #vim.api.nvim_list_tabpages()
  controller.attach = function() end
  controller.render = function() end
  client.session_initialize = function() end
  require("forge").open_harness()
  eq(#vim.api.nvim_list_tabpages(), tab_count + 1)
  eq(state.timeline_tab ~= tab, true)
  assert(vim.api.nvim_win_is_valid(state.transcript_win))
  assert(vim.api.nvim_win_is_valid(state.composer_win))
  local composer = state.composer_win
  require("forge").open_harness()
  eq(#vim.api.nvim_list_tabpages(), tab_count + 1)
  eq(state.composer_win, composer)
  state.startup_trace.finish("test")
end

T["provider_switch_opens_a_new_root_while_another_tab_has_work"] = function()
  dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local activity = dofile("nvim/lua/forge/tests/support/activity.lua")
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  local client = require("forge.client")
  local session = require("forge.session")
  local config = require("forge.infra.config")
  local harness = require("forge.views.harness")
  local source = session.harness
  source.session = { id = "source", provider = "fixture_alpha" }
  source.timeline_tab = vim.api.nvim_get_current_tabpage()
  source.composer_win = vim.api.nvim_get_current_win()
  config.options.harness.provider = "fixture_alpha"
  session.register_harness("source", source)
  activity.set_busy(source, false)
  local other = session.new_harness_state()
  other.session = { id = "other", provider = "fixture_alpha" }
  other.queue = { { id = "other-prompt", text = "queued in another tab" } }
  session.register_harness("other", other)
  activity.set_busy(other, true)
  stub(client, "host_stop", function() error("provider switch stopped the host") end)
  stub(client, "session_initialize", function() error("provider switch restarted the host") end)
  stub(require("forge.views.harness.controller"), "render", function() end)
  local activated, activation
  stub(require("forge.views.harness.session_navigation"), "activate", function(result, options)
    activated, activation = result.session, options
  end)

  eq(harness.switch_provider("fixture_beta", { kind = "new" }), true)
  eq(requests[1].spec, { method = "session.new",
    params = { name = "", source_session_id = "source", provider = "fixture_beta", wait_for_provider = true } })
  eq(#requests, 1)
  eq(activated, nil)
  eq(require("forge.views.harness.health").notice(source).text, "Switching Harness to Fixture 2")

  vim.cmd("tabnew")
  session.select_harness(other)
  local result = { id = "fresh", provider = "fixture_beta" }
  requests[1].callback({ session = result })
  eq(activated, result)
  eq(activation.source_state, source)
  eq(activation.open_mode, "current")
  eq(activation.focus, false)
  eq(source.switching_provider, true)
  activation.on_settled()
  eq(source.switching_provider, false)
  eq(session.selected_harness(), other)
  eq(other.host_error, nil)
  eq(other.queue, { { id = "other-prompt", text = "queued in another tab" } })
  eq(config.options.harness.provider, "fixture_alpha")
  eq(requests[2].spec, { method = "settings.provider.set", params = { provider = "fixture_beta" } })
  requests[2].callback({})
  eq(config.options.harness.provider, "fixture_beta")
end

T["provider_switch_keeps_the_source_on_failure_and_guards_its_work"] = function()
  dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
  local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local activity = dofile("nvim/lua/forge/tests/support/activity.lua")
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  local state = require("forge.session").harness
  local harness = require("forge.views.harness")
  local health = require("forge.views.harness.health")
  local notices = notify.capture({ notifications = true })
  state.session = { id = "source", provider = "fixture_alpha" }
  state.composer_buf = vim.api.nvim_create_buf(false, true)
  stub(require("forge.views.harness.controller"), "render", function() end)
  stub(require("forge.views.harness.session_navigation"), "activate", function() error("failed switch activated") end)
  activity.set_busy(state, true)
  eq(harness.switch_provider("fixture_beta", { kind = "fork" }), false)
  activity.set_busy(state, false)
  state.status = { kind = "awaiting_approval" }
  eq(harness.provider_switch_refusal(), "Cannot switch providers yet: this tab has a turn waiting for an approval. "
    .. "Finish or cancel it first.")
  state.status = { kind = "idle" }
  state.queue = { { id = "source-prompt", text = "queued here" } }
  eq(harness.switch_provider("fixture_beta", { kind = "fork" }), false)
  state.queue = {}
  vim.api.nvim_buf_set_lines(state.composer_buf, 0, -1, false, { "keep this draft" })
  eq(harness.switch_provider("fixture_beta", { kind = "fork" }), false)
  eq(#requests, 0)
  eq(vim.api.nvim_buf_get_lines(state.composer_buf, 0, -1, false), { "keep this draft" })
  vim.api.nvim_buf_set_lines(state.composer_buf, 0, -1, false, { "" })
  local importing = true
  stub(require("forge.views.harness.attachment"), "pending", function() return importing end)
  eq(harness.switch_provider("fixture_beta", { kind = "fork" }), false)
  eq(#requests, 0)
  importing = false

  eq(harness.switch_provider("fixture_beta", { kind = "new" }), true)
  eq(harness.switch_provider("fixture_beta", { kind = "new" }), false)
  requests[1].callback(nil, "provider rejected initialization")
  eq(#requests, 1)
  eq(state.session.id, "source")
  eq(state.host_error, nil)
  eq(state.switching_provider, false)
  local message = "Switching to Fixture 2 failed: provider rejected initialization"
  eq(health.notice(state).text, message)
  eq(vim.tbl_contains(notices:messages(), message), true)
  eq(harness.switch_provider("fixture_beta", { kind = "new" }), true)
  eq(health.notice(state).text, "Switching Harness to Fixture 2")
end

T["switch_provider_fork_requests_a_provider_fork"] = function()
  dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  local state = require("forge.session").harness
  local harness = require("forge.views.harness")
  state.session = { id = "source", provider = "fixture_alpha" }
  state.timeline_tab = vim.api.nvim_get_current_tabpage()
  state.composer_win = vim.api.nvim_get_current_win()
  stub(require("forge.views.harness.controller"), "render", function() end)
  local destination, activation
  stub(require("forge.views.harness.session_navigation"), "activate", function(result, options)
    destination, activation = result.session, options
  end)
  eq(harness.switch_provider("fixture_beta", { kind = "fork", persist_default = false }), true)
  eq(requests[1].spec, { method = "session.new", params = { name = "", source_session_id = "source",
    provider = "fixture_beta", wait_for_provider = true, fork = true } })
  eq(destination, nil)
  requests[1].callback({ session = { id = "forked", provider = "fixture_beta" } })
  eq(destination.id, "forked")
  eq(activation.source_state, state)
  eq(activation.open_mode, "current")
  eq(#requests, 1)
end

T["switch_provider_fork_requires_an_idle_tab"] = function()
  dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local activity = dofile("nvim/lua/forge/tests/support/activity.lua")
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  local state = require("forge.session").harness
  local harness = require("forge.views.harness")
  state.session = { id = "source", provider = "fixture_alpha" }
  state.composer_win = vim.api.nvim_get_current_win()
  stub(require("forge.views.harness.controller"), "render", function() end)
  activity.set_busy(state, true)
  eq(harness.provider_switch_refusal() ~= nil, true)
  eq(harness.switch_provider("fixture_beta", { kind = "fork" }), false)
  eq(#requests, 0)
  eq(state.switching_provider ~= true, true)
end

T["switch_provider_new_chat_leaves_busy_work_running"] = function()
  dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local activity = dofile("nvim/lua/forge/tests/support/activity.lua")
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  local state = require("forge.session").harness
  local harness = require("forge.views.harness")
  state.session = { id = "source", provider = "fixture_alpha" }
  state.composer_win = vim.api.nvim_get_current_win()
  stub(require("forge.views.harness.controller"), "render", function() end)
  activity.set_busy(state, true)
  eq(harness.provider_open_refusal(), nil)
  eq(harness.switch_provider("fixture_beta", { kind = "new" }), true)
  eq(requests[1].spec, { method = "session.new", params = { name = "", source_session_id = "source",
    provider = "fixture_beta", wait_for_provider = true } })
  eq(harness.provider_switch_refusal() ~= nil, true)
end

T["provider_switch_resumes_a_saved_root_without_changing_the_default_from_sessions"] = function()
  dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  local session = require("forge.session")
  local state = session.harness
  local harness = require("forge.views.harness")
  state.session = { id = "source", provider = "fixture_alpha" }
  state.timeline_tab = vim.api.nvim_get_current_tabpage()
  state.composer_win = vim.api.nvim_get_current_win()
  stub(require("forge.views.harness.controller"), "render", function() end)
  local destination, activation
  stub(require("forge.views.harness.session_navigation"), "activate", function(result, options)
    destination, activation = result.session, options
    options.on_settled()
  end)
  eq(harness.switch_provider("fixture_beta",
    { kind = "resume", session_id = "saved", persist_default = false, open_mode = "tab" }), true)
  eq(requests[1].spec, { session_id = "saved", method = "session.resume",
    params = { session_id = "saved" } })
  eq(destination, nil)
  requests[1].callback({ session = { id = "saved", provider = "fixture_beta" } })
  eq(destination.id, "saved")
  eq(activation.open_mode, "tab")
  eq(activation.source_state, state)
  eq(#requests, 1)
  eq(state.session.id, "source")
  eq(state.host_error, nil)
  eq(harness.switch_provider("fixture_beta", { kind = "resume", session_id = "saved" }), true)
  requests[2].callback({ session = { id = "saved", provider = "fixture_beta" } })
  eq(requests[3].spec, { method = "settings.provider.set", params = { provider = "fixture_beta" } })
end

T["cross_provider_resume_retries_from_saved_history_before_saving_the_default"] = function()
  local mock = dofile("nvim/lua/forge/tests/support/mock_client.lua")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
  local session = require("forge.session")
  local harness = require("forge.views.harness")
  local navigation = require("forge.views.harness.session_navigation")
  local saved = require("forge.views.harness.saved_transcript")
  local controller = require("forge.views.harness.controller")
  dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
  local requests = mock.record()
  stub(controller, "render", function() end)
  local destination
  stub(navigation, "activate", function(result) destination = result.session end)
  local state = session.harness
  state.session = { id = "source", provider = "fixture_alpha" }
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab =
    require("forge.views.harness.layout").open("source")
  local source_tab = state.timeline_tab
  local target = { id = "remote", name = "Remote", provider = "fixture_beta", workspace = vim.fn.getcwd() }
  local conflict = { code = "session_lease_conflict", data = { session_id = target.id } }
  local function reply_busy(index)
    eq(requests[index].spec.method, "session.resume")
    requests[index].callback(nil, "lease conflict", conflict)
    eq(requests[index + 1].spec.method, "session.transcript.get")
    requests[index + 1].callback({
      session = target, target = {},
      block = { { id = "saved-row", text = { "committed" }, metadata = { target = {}, decoration = {}, editable_region = {} } } },
    })
  end

  eq(harness.switch_provider(target.provider, {
    kind = "resume", session_id = target.id, open_mode = "tab", persist_default = false,
  }), true)
  reply_busy(1)
  local tab_view
  wait_until(function()
    tab_view = saved.in_tab(vim.api.nvim_get_current_tabpage())
    return tab_view ~= nil
  end, "saved history did not open in a new tab")
  MiniTest.finally(function() pcall(saved.release, tab_view) end)
  eq(tab_view.destination.tab == source_tab, false)
  eq(state.timeline_tab, source_tab)
  eq(state.switching_provider, false)
  eq(#requests, 2)
  vim.api.nvim_set_current_tabpage(source_tab)
  navigation.resume(target.id, { open_mode = "current" })
  eq(vim.api.nvim_get_current_tabpage(), tab_view.destination.tab)
  eq(saved.in_tab(tab_view.destination.tab), tab_view)
  eq(requests[3].spec.method, "session.resume")
  requests[3].callback({ session = target })
  eq(destination, target)
  eq(#requests, 3)

  vim.api.nvim_set_current_tabpage(source_tab)
  session.select_harness(state)
  destination = nil
  eq(harness.switch_provider(target.provider, { kind = "resume", session_id = target.id }), true)
  reply_busy(4)
  wait_until(function() return saved.in_tab(source_tab) end, "saved history did not replace the source tab")
  local current_view = assert(saved.in_tab(source_tab))
  MiniTest.finally(function() pcall(saved.release, current_view) end)
  eq(state.switching_provider, false)
  eq(#requests, 5)
  require("forge.views.harness.saved_navigation").retry(current_view)
  eq(requests[6].spec.method, "session.resume")
  requests[6].callback({ session = target })
  eq(destination, target)
  eq(requests[7].spec, { method = "settings.provider.set", params = { provider = target.provider } })
end

T["reconnect_resumes_the_saved_provider_and_preserves_the_draft"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local client = require("forge.client")
  local state = require("forge.session").harness
  local harness = require("forge.views.harness")
  state.session = { id = "source", provider = "fixture_beta" }
  require("forge.infra.config").options.harness.provider = "fixture_alpha"
  require("forge.views.harness.diagnostic").set(state, "host_error", "Forge host stopped",
    { category = "host", recovery = "reconnect" })
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab =
    require("forge.views.harness.layout").open("source")
  vim.api.nvim_buf_set_lines(state.composer_buf, 0, -1, false, { "keep this draft" })
  stub(require("forge.views.harness.controller"), "render", function() end)
  stub(client, "host_stop", function() error("reconnect stopped the host") end)
  local pending, options, activated
  stub(client, "session_initialize", function(callback, initialize_options)
    pending, options = callback, initialize_options
  end)
  stub(require("forge.views.harness.session_navigation"), "activate", function(result, activation)
    eq(activation.state, state)
    activated = result.session
    activation.on_settled()
  end)
  eq(harness.reconnect(state), true)
  eq(options, { session_id = "source" })
  eq(require("forge.views.harness.health").notice(state).text, "Reconnecting Harness")
  pending({ session = state.session })
  eq(activated, state.session)
  eq(state.switching_provider, false)
  eq(vim.api.nvim_buf_get_lines(state.composer_buf, 0, -1, false), { "keep this draft" })
end

T["cold_lease_conflict_installs_saved_history_in_the_startup_tab"] = function()
  local mock = dofile("nvim/lua/forge/tests/support/mock_client.lua")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
  local requests = mock.record()
  local client = require("forge.client")
  local controller = require("forge.views.harness.controller")
  local saved = require("forge.views.harness.saved_transcript")
  local session = require("forge.session")
  local startup
  stub(controller, "attach", function() error("lease conflict attached the live controller") end)
  stub(controller, "render", function() end)
  stub(client, "session_initialize", function(callback) startup = callback end)
  require("forge.views.harness").open()
  local state = session.harness
  local tab = state.timeline_tab
  local composer = state.composer_buf
  startup(nil, "lease conflict", { code = "session_lease_conflict", data = { session_id = "remote" } })
  eq(requests[1].spec.method, "session.transcript.get")
  eq(requests[1].spec.session_id, "remote")
  eq(vim.api.nvim_buf_is_valid(composer), true)
  requests[1].callback({
    session = { id = "remote", name = "Remote", provider = "codex", workspace = vim.fn.getcwd() },
    target = {},
    block = { { id = "saved-row", text = { "committed" }, metadata = { target = {}, decoration = {}, editable_region = {} } } },
    show_transcript_guides = true,
  })
  wait_until(function() return saved.in_tab(tab) end, "saved history did not replace startup panes")
  local view = assert(saved.in_tab(tab))
  MiniTest.finally(function() pcall(saved.release, view) end)
  eq(vim.api.nvim_buf_get_lines(view.destination.buffer, 0, -1, false), { "committed" })
  eq(vim.api.nvim_buf_is_valid(composer), false)
  eq(#vim.api.nvim_tabpage_list_wins(tab), 1)
  eq(vim.wo[view.destination.window].winbar:find("Read-only · Saved transcript (c-r try to take control)", 1, true) ~= nil, true)
  eq(session.active_session_id(), nil)
  eq(session.harness_by_id.remote, nil)
  eq(#requests, 1)
end

T["replace_session_preserves_requesting_tab_and_handles_failure"] = function()
  local session = require("forge.session")
  local client = require("forge.client")
  local navigation = require("forge.views.harness.session_navigation")
  local harness = require("forge.views.harness")
  local source = session.harness
  source.session = { id = "source" }
  source.timeline_tab = vim.api.nvim_get_current_tabpage()
  source.transcript_win = vim.api.nvim_get_current_win()
  source.composer_win = vim.api.nvim_get_current_win()
  source.transcript_buf = vim.api.nvim_get_current_buf()
  local reply, activation, failure
  client.session_create = function(options, callback)
    eq(options.source_session_id, "source")
    reply = callback
  end
  navigation.begin_new = function() error("replacement opened a pending tab") end
  navigation.activate = function(result, options) activation = { result = result, options = options } end
  require("forge.infra.notifications").error = function(message) failure = message end
  harness.new_session(nil, { open_mode = "current" })
  reply(nil, "creation failed")
  eq(failure, "creation failed")
  eq(source.session.id, "source")
  eq(activation, nil)
  harness.new_session(nil, { open_mode = "current" })
  local other = session.new_harness_state()
  session.select_harness(other)
  reply({ session = { id = "fresh" } })
  eq(activation.result.session.id, "fresh")
  eq(activation.options.state, source)
  eq(activation.options.open_mode, "current")
  eq(activation.options.focus, false)
end

T["new_session_traces_response_and_watches_the_created_view"] = function()
  local session = require("forge.session")
  local navigation = require("forge.views.harness.session_navigation")
  local startup_log = require("forge.harness_startup_log")
  local events, watched, reply = {}, nil, nil
  local state = session.new_harness_state()
  state.transcript_buf = vim.api.nvim_get_current_buf()
  state.timeline_tab = vim.api.nvim_get_current_tabpage()
  startup_log.begin = function(fields)
    eq(fields.operation, "new")
    return {
      mark = function(phase) events[#events + 1] = phase end,
      finish = function(phase) events[#events + 1] = phase end,
      watch = function(buffer) watched = buffer end,
    }
  end
  navigation.begin_new = function() return { state = state } end
  navigation.complete_pending = function() events[#events + 1] = "activated" end
  navigation.fail_pending = function() end
  require("forge.infra.notifications").error = function() end
  require("forge.client").session_create = function(_, callback) reply = callback end
  local harness = require("forge.views.harness")
  harness.new_session()
  eq(events, { "layout.ready", "session.new.dispatch" })
  reply({ session = { id = "created" } })
  eq(events, { "layout.ready", "session.new.dispatch", "session.new.received",
    "snapshot.apply.begin", "activated", "snapshot.apply.end" })
  eq(watched, state.transcript_buf)
  events, watched = {}, nil
  harness.new_session()
  reply(nil, "creation failed")
  eq(events, { "layout.ready", "session.new.dispatch", "session.new.received", "failed" })
  eq(watched, nil)
end

T["opening_prompt_waits_for_selected_session"] = function()
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local navigation = require("forge.views.harness.session_navigation")
  local state = require("forge.session").new_harness_state()
  state.transcript_buf = vim.api.nvim_get_current_buf()
  state.timeline_tab = vim.api.nvim_get_current_tabpage()
  local render, sent, failure
  stub(navigation, "begin_new", function() return { state = state } end)
  stub(navigation, "fail_pending", function(_, message) failure = message end)
  stub(navigation, "complete_pending", function(_, result)
    state.session = result.session
    state.presentation = { when_rendered = function(callback) render = callback end }
  end)
  stub(require("forge.views.harness.controller"), "submit_initial_prompt", function(target, text)
    sent = { target.session.id, text }
  end)
  local selection = { provider = "mock", model = "example", reasoning_effort = "high" }
  local forge = require("forge")
  forge.new_harness_session("investigate", selection)
  eq(requests[1].spec, { method = "session.new", params = selection })
  requests[1].callback(nil, "unsupported effort")
  eq(failure, "unsupported effort")
  eq(render, nil)
  eq(sent, nil)
  forge.new_harness_session("investigate", selection)
  requests[2].callback({ session = { id = "target" } })
  eq(sent, nil)
  render(true)
  eq(sent, { "target", "investigate" })
end

return T
