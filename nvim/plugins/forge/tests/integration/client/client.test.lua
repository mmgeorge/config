local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local provider_catalog = dofile("nvim/plugins/forge/tests/support/provider_catalog.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["a nested editor event loop cannot acknowledge a frame twice"] = function()
  local receive = require("forge.receive")
  local messages, bytes, frames = {}, 0, 0
  local receiver
  receiver = receive.new({
    decode = function(line) return line end,
    dispatch = function(line)
      table.insert(messages, line)
      if #messages == 1 then
        receive.push(receiver, "pear\n")
        local resumed = false
        vim.schedule(function() resumed = true end)
        wait_until(function() return resumed end, "nested editor event did not run")
      end
    end,
    consumed = function(size, count) bytes, frames = bytes + size, frames + count end,
  })
  MiniTest.finally(function() receive.close(receiver) end)
  receive.push(receiver, "fig\n")
  wait_until(function() return frames >= 2 end, "missing acknowledgements")
  eq(messages, { "fig", "pear" })
  eq({ bytes, frames }, { 9, 2 })
end

T["explicit pruning reports the result from a separate process"] = function()
  local client = require("forge.client")
  local notices = notify.capture()
  local executable = "forge-prune-fixture"
  stub(require("forge.builder"), "binary_path", function() return executable end)
  stub(vim.fn, "executable", function(path) return path == executable and 1 or 0 end)
  stub(vim, "system", function(command, _, complete)
    eq(command, {
      executable, "prune", "--data-root", vim.fs.joinpath(vim.fn.stdpath("data"), "forge", "harness"),
    })
    complete({ code = 0, stdout = '{"removed_objects":2}', stderr = "" })
    return {}
  end)
  client.prune_history()
  wait_until(function() return #notices > 0 end, "prune did not report completion")
  eq(notices:messages(), { "History pruned. Removed 2 objects." })
end

---@param on_request fun(request: { id: integer, method: string, params: table })
local function mock_host(on_request)
  local client = require("forge.client")
  local host = { launches = 0, provider_registry = provider_catalog.registry() }
  local protocol_version = require("forge.protocol").VERSION
  stub(require("forge.builder"), "ensure", function(callback)
    callback({ ok = true, path = "client-fixture" })
  end)
  MiniTest.finally(function() pcall(client._host_reset_for_test) end)
  client._host_set_launcher_for_test(function(_, options, on_exit)
    local exited = false
    local function exit(result)
      if exited then return end
      exited = true
      on_exit(result)
    end
    host.launches = host.launches + 1
    host.exit = exit
    host.stdout = function(chunk) options.stdout(nil, chunk) end
    host.emit = function(message) host.stdout(vim.json.encode(message) .. "\n") end
    return {
      pid = 123,
      kill = function(_, signal)
        if host.kill then host.kill(signal) end
      end,
      wait = function() return { code = 0 } end,
      write = function(_, encoded)
        if exited then return end
        local request = vim.json.decode(encoded)
        if request.method == "host.initialize" then
          host.emit({ id = request.id, result = { protocol_version = protocol_version,
            provider_registry = host.provider_registry } })
        elseif request.method == "session.initialize" then
          host.initialize_params = request.params
          host.emit({ id = request.id, result = host.initial_session or {} })
        elseif request.method == "host.shutdown" then
          if not host.delay_shutdown then vim.schedule(function() exit({ code = 0 }) end) end
        elseif request.method ~= "host.transport.consumed" then
          on_request(request)
        end
      end,
    }
  end)
  return host
end

T["session initialization reports plugin source locations"] = function()
  local client = require("forge.client")
  local config = require("forge.infra.config").options.harness
  local catalog = vim.fs.joinpath(vim.fn.tempname(), "catalog")
  stub(config, "config_dir", catalog)
  local host = mock_host(function(request) error("unexpected request " .. request.method) end)
  local done, failure
  client.session_initialize(function(_, err)
    done, failure = true, err
  end, { services_only = true })
  wait_until(function() return done end, "session initialization did not finish")
  eq(failure, nil)

  local path = debug.getinfo(client.session_initialize, "S").source:sub(2)
  local editor = vim.fs.dirname(vim.uv.fs_realpath(path) or path)
  local root = vim.fs.dirname(vim.fs.dirname(editor))
  eq(host.initialize_params.config_dir, catalog)
  eq(host.initialize_params.source_locations, {
    editor_source = editor,
    forge_rust = vim.fs.joinpath(root, "rust"),
    documentation = vim.fs.joinpath(root, "contributing", "README.md"),
  })
end

T["warm initialization reads the current initial session"] = function()
  local client = require("forge.client")
  local resume
  local host = mock_host(function(request)
    eq(request.method, "session.resume")
    eq(request.session_id, "greenhouse")
    resume = request
  end)
  host.initial_session = { session = { id = "greenhouse" }, runtime_epoch = "garden-owner", snapshot_revision = 1 }
  local opened, failure
  client.session_initialize(function(result, err) opened, failure = result, err end)
  wait_until(function() return opened or failure end, "initial session never opened")
  eq(opened, host.initial_session)

  local current
  client.session_initialize(function(result, err) current, failure = result, err end)
  wait_until(function() return resume or failure end, "warm initialization never requested the active session")
  local latest = { session = { id = "greenhouse" }, runtime_epoch = "garden-owner", snapshot_revision = 2 }
  host.emit({ id = resume.id, result = latest })
  wait_until(function() return current or failure end, "warm initialization never completed")
  eq(current, latest)
  eq(host.launches, 1)
end

T["host startup rejects a missing provider registry"] = function()
  local client = require("forge.client")
  local host = mock_host(function(request) error("unexpected request " .. request.method) end)
  host.provider_registry = nil
  local failure
  client.host_start(function(_, err) failure = err end)
  wait_until(function() return failure ~= nil end, "missing handshake registry was accepted")
  assert(failure:find("invalid provider registry", 1, true))
end

T["a cold host can open a pull request as its first document"] = function()
  local rpc = require("forge.rpc")
  local github = rpc.github
  local presentation = mock_client.recording("review-semantic.json").initial
  local document = presentation.snapshot.document
  local replies = {
    [rpc.method_name(github.review_document_open)] = { document = document, field = presentation.field },
    [rpc.method_name(github.issue_document)] = { content_id = "pr-7", projects = {} },
    [rpc.method_name(github.review_document_header_load)] = { ready = true },
    [rpc.method_name(github.review_document_render)] = presentation,
    [rpc.method_name(github.review_document_load)] = {},
    [rpc.method_name(github.review_document_view_set)] = vim.NIL,
    [rpc.method_name(github.review_document_close)] = {},
    [rpc.method_name(github.actor_get)] = { login = "viewer" },
    [rpc.method_name(rpc.review_thread_list)] = {},
    [rpc.method_name(rpc.harper_settings)] = {},
  }
  local host
  host = mock_host(function(request)
    host.emit({ id = request.id, result = assert(replies[request.method], request.method) })
  end)
  stub(require("forge.text.service"), "initialize", function() end)
  stub(require("forge.description_markdown"), "attach", function() return nil end)
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  require("forge.views.review.document").open({ directory = vim.fn.getcwd(), number = 7,
    repository = { hostname = "github.example", owner = "owner", name = "project" } })
  wait_until(function()
    return vim.fn.expand("%:t") == "pr-7"
  end, "PR did not open on the newly started host", { errors = errors })
end

local function force_mock_host_shutdown(windows)
  local client = require("forge.client")
  local ready = false
  client.host_start(function(_, failure)
    eq(failure, nil)
    ready = true
  end)
  wait_until(function() return ready end, "mock host did not finish starting")
  local has = vim.fn.has
  stub(vim.fn, "has", function(feature)
    if feature == "win32" then return windows and 1 or 0 end
    return has(feature)
  end)
  local drain
  stub(vim.uv, "new_timer", function()
    return {
      start = function(_, _, _, callback) drain = callback end,
      is_closing = function() return false end,
      stop = function() end,
      close = function() end,
    }
  end)
  client.host_stop()
  drain()
end

T["forced_shutdown_reports_unix_kill_failure"] = function()
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local host = mock_host(function() end)
  host.delay_shutdown = true
  host.kill = function(signal)
    if signal == 9 then error("permission denied", 0) end
  end
  stub(vim, "defer_fn", function(callback) vim.schedule(callback) end)
  force_mock_host_shutdown(false)
  wait_until(function() return #diagnostics >= 2 end, "forced shutdown did not report the kill failure")
  eq(diagnostics:messages()[2], "Forge forced shutdown could not kill its process: permission denied")
end

T["forced_shutdown_reports_taskkill_exit_without_stderr"] = function()
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local host = mock_host(function() end)
  host.delay_shutdown = true
  stub(vim, "system", function(_, _, callback)
    callback({ code = 5, stderr = "  ", signal = 0 })
    return {}
  end)
  force_mock_host_shutdown(true)
  wait_until(function() return #diagnostics >= 2 end, "forced shutdown did not report the taskkill exit")
  eq(diagnostics:messages()[2], "Forge forced shutdown failed: taskkill exited with code 5 (signal 0)")
end

T["publication_replay"] = function()
  local client = require("forge.client")
  local snapshot = require("forge.views.harness.snapshot")
  local received = {}
  local snapshot_request
  local host = mock_host(function(request)
    if request.method == "session.active.state.get" then snapshot_request = request end
  end)
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local function event(sequence, name, payload, session_id)
    payload = payload or { revision = sequence }
    payload._publication = { sequence = sequence }
    return { session_id = session_id or "replay", event = name or "input_changed", payload = payload }
  end
  local function page(state, revision, high_water, events)
    local entries = {}
    for _, message in ipairs(events or {}) do
      entries[#entries + 1] = { sequence = message.payload._publication.sequence, event = message }
    end
    return { session = state.session, runtime_epoch = state.runtime_epoch, snapshot_revision = revision,
      owner_publication = { receipt_id = "page-" .. revision, high_water = high_water,
        after = state.publication_cursor, through = high_water, more = false, events = entries } }
  end
  -- The transport replays a page's retained events when the response carrying it arrives, before
  -- the caller adopts the snapshot, so each delivery takes both steps in that order.
  local function deliver(target, result)
    client.replay_publication(result)
    return snapshot.apply(target, result)
  end
  local ready = false
  client.host_start(function(_, error) assert(not error) ready = true end)
  wait_until(function() return ready end, "mock host did not finish starting")
  local emit = host.emit
  client.session_events_subscribe(function(name, payload, session_id)
    received[#received + 1] = { name = name, sequence = payload._publication and payload._publication.sequence,
      session_id = session_id }
  end)
  local state = { session = { id = "replay" }, runtime_epoch = "first", publication_cursor = 3 }
  local historical_error = event(4, "background_error", { error = "historical failure" })
  local initial_page = page(state, 1, 5, { historical_error })
  initial_page.owner_publication.more, initial_page.owner_publication.through = true, 4
  assert(deliver(state, initial_page))
  assert(#errors == 0 and #received == 0, "initial attachment replayed historical one-shot effects")
  assert(state.publication_cursor == 3, "consumption advanced the durable acknowledgement cursor")
  emit(event(6))
  wait_until(function() return #received == 1 end, "live publication 6 was not delivered")
  assert(deliver(state, page(state, 2, 5, { event(5) })))
  assert(#received == 1, "later initial page replayed history or hid a new live event")
  local completion = event(7, "command_completed", { id = "missed-command", revision = 1 })
  local consumed
  local session = require("forge.session")
  local initiating = session.new_harness_state()
  initiating.session = state.session
  session.register_harness(state.session.id, initiating)
  session.select_harness(initiating)
  require("forge.rpc").active.state_get(state.session.id, {}, function(result, failure)
    -- A consumer can discard a stale snapshot. The receipt must reach its subscribers either way.
    consumed = { sequence = received[2] and received[2].sequence, has_result = result ~= nil, failure = failure,
      selected = session.harness }
  end)
  wait_until(function() return snapshot_request or consumed end, "mock host did not receive the snapshot request")
  assert(snapshot_request, consumed and consumed.failure)
  local selected = session.new_harness_state()
  session.select_harness(selected)
  host.emit({ id = snapshot_request.id, result = page(state, 3, 7, { event(6), completion }) })
  wait_until(function() return consumed end, "snapshot callback did not run")
  eq(consumed.selected == selected, true)
  eq(consumed.failure, nil)
  eq(consumed.has_result, true)
  eq(consumed.sequence, 7)
  assert(#received == 2 and received[2].sequence == 7 and received[2].name == "command_completed",
    "live/page duplication or missed command completion recovery failed")
  emit(completion)
  emit(event(9))
  wait_until(function() return #received == 3 end, "live publication 9 was not delivered")
  assert(deliver(state, page(state, 4, 9, { event(8), event(9) })))
  assert(#received == 4 and received[4].sequence == 8, "out-of-order live event swallowed a missing publication")
  -- Runtime changes preserve the session-wide sequence; final canonical state wins over replay.
  local final_state_seen
  client.session_events_subscribe(function(name, payload)
    if name == "input_changed" and payload.revision == 10 then
      final_state_seen = state.runtime_epoch
      state.status = { kind = "replayed" }
    end
  end)
  local replacement = page(state, 1, 10, { event(9), event(10) })
  replacement.runtime_epoch, replacement.status = "replacement", { kind = "idle" }
  assert(deliver(state, replacement))
  assert(#received == 5 and final_state_seen == "first" and state.status.kind == "idle"
    and state.runtime_epoch == "replacement", "runtime replay did not precede its final canonical snapshot")
  -- A host generation change starts a fresh baseline without historical notifications.
  client._client.generation = client._client.generation + 1
  emit = function(message) client._client.receiver.options.dispatch(message) end
  assert(deliver(state, page(state, 2, 12, { event(11, "background_error", { error = "old host failure" }), event(12) })))
  assert(#received == 5 and #errors == 0, "new host replayed historical notifications")
  emit(event(13))
  wait_until(function() return #received == 6 end, "replacement host publication 13 was not delivered")
  assert(received[6].sequence == 13)
  local other = { session = { id = "other" }, runtime_epoch = "other" }
  assert(deliver(other, page(other, 1, 2, { event(2, nil, nil, "other") })))
  emit(event(3, nil, nil, "other"))
  wait_until(function() return #received == 7 end, "other session's publication 3 was not delivered")
  assert(received[7].session_id == "other", "sessions shared a publication sequence gate")

  local function live(sequence, epoch, retained_sequence)
    local message = event(retained_sequence)
    message.payload._live_publication = { epoch = epoch, sequence = sequence }
    emit(message)
  end
  local function install(epoch, sequence)
    client.adopt_live_publication({ session = state.session, live_publication = {
      epoch = epoch, sequence = sequence,
    } })
  end
  install("owner-a", 1)
  live(3, "owner-a", 14)
  live(4, "owner-a", 15)
  assert(#received == 8 and received[8].name == "state_invalidated")
  install("owner-a", 3)
  assert(#received == 9 and received[9].sequence == 15)
  install("owner-b", 0)
  live(5, "owner-a", 16)
  live(1, "owner-b", 17)
  assert(#received == 10 and received[10].sequence == 17, "superseded owner changed the view")

  local current_tab = vim.api.nvim_get_current_tabpage()
  state.timeline_tab = current_tab
  session.select_harness(state)
  emit(event(4, "background_error", { error = "other session failure" }, "other"))
  emit(event(18, "background_error", { error = "viewed session failure" }))
  state.timeline_tab = nil
  emit(event(19, "background_error", { error = "hidden session failure" }))
  state.timeline_tab = current_tab
  local retained = event(20, "background_error", { error = "retained session failure" })
  assert(deliver(state, page(state, 3, 20, { retained })))
  MiniTest.expect.equality(errors:messages(), { "viewed session failure" })
  MiniTest.expect.equality(#received, 10)

  local delayed = event(21, "background_error", { error = "queued session failure" })
  delayed.payload._live_publication = { epoch = "owner-b", sequence = 3 }
  emit(delayed)
  install("owner-b", 2)
  MiniTest.expect.equality(errors:messages(), { "viewed session failure" })
  MiniTest.expect.equality(received[11].name, "state_invalidated")
  MiniTest.expect.equality(#received, 11)
end

T["first_attachment_reconciles_a_live_delta_that_arrived_before_its_baseline"] = function()
  local client = require("forge.client")
  local host = mock_host(function() end)
  local ready = false
  client.host_start(function(_, failure) assert(not failure) ready = true end)
  wait_until(function() return ready end, "mock host did not finish starting")
  local delivered = {}
  client.session_events_subscribe(function(name, payload, id)
    delivered[#delivered + 1] = { name, id, payload.live_gap }
  end)
  host.emit({ session_id = "orchard", event = "input_changed", payload = {
    revision = 2, _live_publication = { epoch = "orchard-owner", sequence = 2 },
  } })
  host.emit({ session_id = "meadow", event = "document_changed", payload = {
    revision = 3, _live_owner_epoch = "meadow-owner",
  } })
  wait_until(function() return #delivered == 2 end, "pre-attachment pushes did not arrive")
  client.adopt_live_publication({ session = { id = "orchard" },
    live_publication = { epoch = "orchard-owner", sequence = 1 }, timeline_revision = 0 })
  eq(delivered[3], { "state_invalidated", "orchard", true })
  client.adopt_live_publication({ session = { id = "orchard" },
    live_publication = { epoch = "orchard-owner", sequence = 2 }, timeline_revision = 0 })
  eq(#delivered, 3)
  client.adopt_live_publication({ session = { id = "meadow" },
    live_publication = { epoch = "meadow-owner", sequence = 0 }, timeline_revision = 3 })
  eq(#delivered, 3)
end

T["multipart_reply_waits_for_completion_without_blocking_other_requests"] = function()
  local client = require("forge.client")
  local requests, replies = {}, {}
  local host = mock_host(function(request) requests[#requests + 1] = request.id end)
  for index = 1, 2 do
    client.request({ method = "repository.status.document", params = {} }, function(result, failure)
      replies[#replies + 1] = { index = index, result = result, failure = failure }
    end)
  end
  wait_until(function() return #requests == 2 end, "mock host did not receive both status requests")

  local body = { text = '日本語 "quote"\\\nnext line' }
  local message = vim.json.encode({ id = requests[1], result = body })
  local split = assert(message:find("日本語", 1, true)) - 1
  for sequence, chunk in ipairs({ message:sub(1, split), message:sub(split + 1) }) do
    host.emit({ request_id = requests[1], event = "result.part", payload = {
      sequence = sequence - 1, part_count = 2, total_bytes = #message, payload = chunk,
    } })
  end
  host.emit({ id = requests[2], result = { revision = 2 } })
  wait_until(function() return #replies > 0 end, "an incomplete transfer blocked an independent reply")
  eq(replies, { { index = 2, result = { revision = 2 } } })

  local completion = { request_id = requests[1], event = "result.complete",
    payload = { part_count = 2, total_bytes = #message } }
  host.emit(completion)
  host.emit(completion)
  wait_until(function() return #replies >= 2 end, "completed transfer did not reach the callback")
  isolation.drain_scheduled_work()
  eq(replies, { { index = 2, result = { revision = 2 } }, { index = 1, result = body } })
end

T["a replaced session ignores the previous owner reply"] = function()
  local client, session = require("forge.client"), require("forge.session")
  local requests = {}
  local host = mock_host(function(request) requests[#requests + 1] = request end)
  local function snapshot(epoch, revision)
    return { session = { id = "garden" }, runtime_epoch = epoch, snapshot_revision = revision }
  end
  local function request()
    local completed = false
    client.request({ session_id = "garden", method = "session.active.state.get" }, function(_, failure)
      assert(not failure, failure)
      completed = true
    end)
    return function() return completed end
  end

  local cached = request()
  wait_until(function() return #requests == 1 end, "initial snapshot request never arrived")
  host.emit({ id = requests[1].id, result = snapshot("cached", 1) })
  wait_until(cached, "initial snapshot never arrived")
  session.harness_by_id.garden = snapshot("active", 2)
  local delayed = request()
  wait_until(function() return #requests == 2 end, "second snapshot request never arrived")
  eq(client._client.pending[requests[2].id].runtime_epoch, "active")
  session.harness_by_id.garden = snapshot("replacement", 1)
  host.emit({ id = requests[2].id, result = snapshot("active", 3) })
  wait_until(delayed, "previous owner reply never arrived")
  eq(client._client.owner_by_session.garden.runtime_epoch, "cached")
  eq(session.harness_by_id.garden.runtime_epoch, "replacement")
end

T["partial history clearing retires only cleared views"] = function()
  local client, session = require("forge.client"), require("forge.session")
  require("forge.views.harness")
  local navigation = require("forge.views.harness.session_navigation")
  local executable = "garden-history-fixture"
  local notices = notify.capture()
  stub(require("forge.builder"), "binary_path", function() return executable end)
  stub(vim.fn, "executable", function(path) return path == executable and 1 or 0 end)
  local view = session.new_harness_state()
  view.session = { id = "garden" }
  session.harness_by_id.garden = view
  stub(vim, "system", function(_, _, complete)
    complete({ code = 1, stdout = vim.json.encode({
      current_cleared = true, retained = { { path = "older", message = "still open" } },
    }), stderr = "" })
    return {}
  end)
  local failure
  client.history_clear(function(error_message) failure = error_message end, navigation.history_clear)
  wait_until(function() return failure ~= nil end, "partial history clear did not finish")
  eq(failure, "older: still open")
  eq(notices:messages(), { "History clear failed: older: still open" })
  eq(session.harness_by_id.garden, nil)
  eq(view.session, nil)
end

T["command aliases retain their request and recovery identity"] = function()
  local client = require("forge.client")
  local requests = {}
  local host = mock_host(function(request) requests[#requests + 1] = request end)
  local method = "session.active.command.apply"
  local params = { action = "plan", operation_id = "garden-plan", prompt = "Map the beds" }
  local failure, detail
  client.request({ session_id = "garden", method = method, params = params }, function(_, err, info)
    failure, detail = err, info
  end)
  wait_until(function() return #requests == 1 end, "plan alias was never dispatched")
  eq(requests[1].method, method)
  eq(requests[1].params.action, params.action)
  eq(requests[1].params.prompt, params.prompt)
  eq(requests[1].params.operation_id, params.operation_id)
  local id = requests[1].params._command.id
  host.emit({ id = requests[1].id, error = { code = "command_observation_lost", message = "Unconfirmed" } })
  wait_until(function() return #requests == 2 end, "command status request did not arrive")
  eq(requests[2].method, "session.active.command.status.get")
  eq(requests[2].params.id, id)
  host.emit({ id = requests[2].id, result = { state = "outcome_unknown" } })
  wait_until(function() return failure ~= nil end, "uncertain alias outcome did not arrive")
  eq(detail.operation_id, id)
  eq(#requests, 2)
end

T["host_exit_mid_frame_releases_pending_requests_and_allows_restart"] = function()
  local client = require("forge.client")
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local request
  local host = mock_host(function(received) request = received end)
  local stopped, outcome
  client.session_events_subscribe(function(event)
    if event == "host_stopped" then stopped = true end
  end)
  client.request({ method = "repository.status.document", params = {} }, function(_, failure, detail)
    outcome = { code = detail and detail.code, failure = failure, stopped = stopped }
  end)
  wait_until(function() return request or outcome end, "mock host did not receive the status request")
  assert(request, outcome and outcome.failure)
  host.stdout('{"id":')
  host.exit({ code = 0 })
  wait_until(function() return outcome end, "host exit left the status request pending")
  eq(outcome.code, "outcome_unknown")
  eq(outcome.stopped, true)
  eq(vim.iter(diagnostics:messages()):any(function(message)
    return message:find("ended inside a frame", 1, true) ~= nil
  end), true)

  local restarted
  client.host_start(function(result, failure) restarted = { result = result, failure = failure } end)
  wait_until(function() return restarted end, "replacement host did not complete its handshake")
  eq(restarted.failure, nil)
  eq(host.launches, 2)
end

T["command_reconciliation"] = function()
  local replica = require("forge.replica").new({ count = 0 }, 0, function(value, intent) value.count = value.count + intent.amount end)
  replica.begin("first", { amount = 1 })
  replica.begin("second", { amount = 2 })
  assert(replica.view().count == 3)
  replica.remove("first")
  assert(replica.view().count == 2, "rejecting one operation restored an old application snapshot")
  assert(not replica.patch(1, 2, function(value) value.count = 10 end))
  assert(not replica.patch(0, 1, function(value) value.count = 10 end), "a delta advanced a replica awaiting recovery")
  assert(replica.view().count == 2)
  replica.replace({ count = 5 }, 2)
  assert(replica.view().count == 7 and not replica.needs_snapshot())
  local exposed = replica.view()
  exposed.count = 100
  assert(replica.view().count == 7, "view mutation changed authoritative state")

  require("forge").setup({ walkthrough_inventory = "sem", harness = { provider = "mock" } })
  local view = require("forge.views.harness.plan_question")
  local pending, continued = {}, 0
  local initial = { revision = 1, answer_revision = 0, answer = {}, current_index = 0,
    question_set = { id = "delayed", questions = {
      { id = "first", header = "First", question = "First?", options = { { label = "Yes", description = "First choice" } }, allow_freeform = true },
      { id = "second", header = "Second", question = "Second?", options = { { label = "Yes", description = "Second choice" } }, allow_freeform = true },
    } } }
  local host = { transcript_win = vim.api.nvim_get_current_win(),
    answer = function(params, callback) pending[#pending + 1] = { params = params, callback = callback } end,
    continue = function() continued = continued + 1 end }
  view.open(initial, host)
  keymap.invoke("<CR>")
  assert(#pending == 1 and view._state_for_test().state.page_index == 2, "answer waited for its acknowledgement before advancing")
  keymap.invoke("<CR>")
  assert(#pending == 2)
  local footer = vim.api.nvim_win_get_config(view._state_for_test().win).footer[1][1]
  assert(footer:find("y Submit answers  n Revise answers", 1, true))
  keymap.invoke("y")
  assert(not view.is_open() and continued == 0, "continuation ran before answers committed")
  local first = vim.deepcopy(initial)
  first.answer_revision, first.current_index = 1, 1
  first.answer = { { question_id = "first", response = pending[1].params.response } }
  local second = vim.deepcopy(first)
  second.answer_revision, second.current_index = 2, 2
  second.answer[#second.answer + 1] = { question_id = "second", response = pending[2].params.response }
  pending[2].callback(second)
  assert(continued == 0, "a newer acknowledgement discarded another pending operation")
  pending[1].callback(first)
  assert(continued == 1, "confirmed answers did not resume exactly once")
  pending[1].callback(first)
  assert(continued == 1, "duplicate acknowledgement resumed twice")

  local command = require("forge.command")
  local client = require("forge.client")
  local broker = mock_client.new()
  local requests, outcome = {}, {}
  vim.defer_fn = function() error("command recovery installed a polling timer") end
  -- Drive the command transport directly so the same callback can arrive twice.
  local function transport(_, method, params, callback, sending)
    if sending then sending(broker.generation) end
    requests[#requests + 1] = { method = method, params = params, callback = callback }
  end
  command.dispatch(client, transport, "session", "session.active.rename", { name = "New name" },
    function(result, failure) outcome[#outcome + 1] = { result = result, failure = failure } end)
  requests[1].callback(nil, "lost acknowledgement")
  assert(requests[2].method == "session.active.command.status.get", "unknown delivery replayed the mutation")
  requests[2].callback({ state = "active" })
  assert(#requests == 2 and #outcome == 0, "running work was polled or marked complete")
  broker:publish("command_completed", { id = requests[1].params._command.id, revision = 3 }, "session")
  assert(#requests == 3 and requests[3].method == "session.active.command.status.get")
  requests[3].callback({ state = "completed", response = { result = { name = "New name" } } })
  assert(#outcome == 1 and outcome[1].result.name == "New name")
  requests[1].callback({ name = "New name" })
  broker:publish("command_completed", { id = requests[1].params._command.id, revision = 3 }, "session")
  assert(#outcome == 1 and #requests == 3 and broker:subscriber_count() == 0, "completed command retained a waiter or replayed")
  command.dispatch(client, transport, "session", "session.active.rename", { name = "Uncertain" },
    function(_, failure) outcome[#outcome + 1] = { failure = failure } end)
  broker.generation = 2
  requests[4].callback(nil, "host stopped")
  assert(#requests == 4 and outcome[2].failure:find("Host restarted", 1, true), "host replacement replayed a mutation")
  command.dispatch(client, transport, "session", "session.active.question.answer", {
    command = { operation_id = "question-intent", question_id = "question", revision = 1, action = { kind = "skip" } },
  }, function() end)
  assert(requests[#requests].params._command.id == "question-intent", "question command changed recovery identity")
  requests[#requests].callback({})
  assert(broker:subscriber_count() == 0)

  -- A recovered plan mutation may need one readback through its original review route.
  local offset = #requests
  local reviewed = {}
  command.dispatch(client, transport, "session", "session.active.plan.entity.rename", {
    review_document = { id = "review" }, plan_id = "plan", entity_id = "entity", name = "Renamed",
  }, function(result, failure) reviewed[#reviewed + 1] = { result = result, failure = failure } end, true)
  requests[offset + 1].callback(nil, "lost response")
  requests[offset + 2].callback({ state = "completed", response = { result = { review_reload_required = true } } })
  assert(#requests == offset + 3, "recovered review was not read back")
  requests[offset + 3].callback(nil, "lost review response")
  requests[offset + 4].callback({ state = "completed", response = { result = { review_reload_required = true } } })
  assert(#requests == offset + 4 and #reviewed == 1, "review recovery repeated its mutation indefinitely")
  assert(broker:subscriber_count() == 0, "review recovery retained its subscription")

  -- Completion arriving during the status read must wake the retained waiter.
  offset = #requests
  local raced = 0
  command.dispatch(client, transport, "session", "session.active.rename", { name = "Raced" }, function() raced = raced + 1 end)
  requests[offset + 1].callback(nil, "lost response")
  broker:publish("command_completed", { id = requests[offset + 1].params._command.id, revision = 2 }, "session")
  requests[offset + 2].callback({ state = "active" })
  assert(#requests == offset + 3, "completion raced past the retained waiter")
  requests[offset + 3].callback({ state = "completed", response = { result = {} } })
  assert(raced == 1 and broker:subscriber_count() == 0)
end

T["active_stop_invalidates_the_matching_session_owner"] = function()
  local client = require("forge.client")
  local host
  local request_seen

  host = mock_host(function(request)
    request_seen = request
    client._client.initial_session_id = "stopped-session"
    client._client.owner_by_session["stopped-session"] = { runtime_epoch = "epoch-a", snapshot_revision = 1 }
    host.emit({ id = request.id, result = { stopped = request.session_id, runtime_epoch = "epoch-a" } })
  end)
  local completion
  require("forge.rpc").active.stop("stopped-session", {}, function(result, failure)
    completion = { result = result, failure = failure }
  end)
  wait_until(function() return completion ~= nil end, "stop response did not reach its callback")
  eq(request_seen.method, "session.active.stop")
  eq(request_seen.session_id, "stopped-session")
  eq(completion.failure, nil)
  eq(completion.result, { stopped = "stopped-session", runtime_epoch = "epoch-a" })
  eq(client.stopped_initial_session_id(), "stopped-session")
  eq(client._client.owner_by_session["stopped-session"], nil)
end

return T
