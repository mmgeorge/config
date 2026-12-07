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
  eq(harness.switch_provider("fixture_beta", { kind = "new" }), false)
  activity.set_busy(state, false)
  state.status = { kind = "awaiting_approval" }
  eq(harness.provider_switch_refusal(), "Cannot switch providers yet: this tab has a turn waiting for an approval. "
    .. "Finish or cancel it first.")
  state.status = { kind = "idle" }
  state.queue = { { id = "source-prompt", text = "queued here" } }
  eq(harness.switch_provider("fixture_beta", { kind = "new" }), false)
  state.queue = {}
  vim.api.nvim_buf_set_lines(state.composer_buf, 0, -1, false, { "keep this draft" })
  eq(harness.switch_provider("fixture_beta", { kind = "new" }), false)
  eq(#requests, 0)
  eq(vim.api.nvim_buf_get_lines(state.composer_buf, 0, -1, false), { "keep this draft" })
  vim.api.nvim_buf_set_lines(state.composer_buf, 0, -1, false, { "" })
  local importing = true
  stub(require("forge.views.harness.attachment"), "pending", function() return importing end)
  eq(harness.switch_provider("fixture_beta", { kind = "new" }), false)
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
  end)
  eq(harness.switch_provider("fixture_beta",
    { kind = "resume", session_id = "saved", persist_default = false, open_mode = "tab" }), true)
  eq(requests[1].spec, { session_id = "saved", method = "session.resume",
    params = { session_id = "saved", wait_for_provider = true } })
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

T["reconnect_resumes_the_saved_provider_and_preserves_the_draft"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local client = require("forge.client")
  local state = require("forge.session").harness
  local harness = require("forge.views.harness")
  state.session = { id = "source", provider = "fixture_beta" }
  require("forge.infra.config").options.harness.provider = "fixture_alpha"
  require("forge.views.harness.diagnostic").set(state, "host_error", "Forge host stopped",
    { category = "host", recovery = "reconnect" })
  state.composer_buf = vim.api.nvim_create_buf(false, true)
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

T["lease_conflict_options_offer_fork_when_supported"] = function()
  local harness = require("forge.views.harness")
  local function values(conflict)
    return vim.tbl_map(function(option) return option.value end, harness.lease_conflict_options(conflict))
  end
  eq(values({ native_fork = true }), { "new", "select", "fork", "retry" })
  eq(values({}), { "new", "select", "retry" })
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

return T
