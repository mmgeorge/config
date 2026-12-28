local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local provider_catalog = dofile("nvim/plugins/forge/tests/support/provider_catalog.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["a nested editor event loop cannot acknowledge a frame twice"] = function()
  local receive = require("forge.receive")
  local messages, frames = {}, 0
  local receiver
  receiver = receive.new({
    decode = function(line) return line end,
    handle_message = function(line)
      table.insert(messages, line)
      if #messages == 1 then
        receive.push(receiver, "pear\n")
        local resumed = false
        vim.schedule(function() resumed = true end)
        wait_until(function() return resumed end, "nested editor event did not run")
      end
    end,
    consumed = function(count) frames = frames + count end,
  })
  MiniTest.finally(function() receive.close(receiver) end)
  receive.push(receiver, "fig\n")
  wait_until(function() return frames >= 2 end, "missing acknowledgements")
  eq(messages, { "fig", "pear" })
  eq(frames, 2)
end

---@param on_request fun(request: { id: integer, method: string, params: table })
local function mock_host(on_request)
  local client = require("forge.client")
  local host = { launches = 0, provider_registry = provider_catalog.registry(), acknowledgements = {}, writes_after_close = 0 }
  local protocol_version = require("forge.protocol").VERSION
  stub(require("forge.builder"), "ensure", function(callback)
    callback({ ok = true, path = "client-fixture" })
  end)
  stub(require("forge.builder"), "acquire", function(path, callback)
    callback({ path = path, release = function() end })
  end)
  MiniTest.finally(function() pcall(client._host_reset_for_test) end)
  client._host_set_launcher_for_test(function(_, options, on_exit)
    local exited = false
    local input_closed = false
    local function exit(result)
      if exited then return end
      exited = true
      on_exit(result)
    end
    host.launches = host.launches + 1
    host.input_closed = false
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
        if input_closed then
          host.writes_after_close = host.writes_after_close + 1
          error("write after host stdin closed")
        end
        if exited then return end
        if encoded == nil then
          input_closed = true
          host.input_closed = true
          if not host.delay_exit then vim.schedule(function() exit({ code = 0 }) end) end
          return
        end
        local request = vim.json.decode(encoded)
        if request.method == "host.initialize" then
          if host.rejection then
            host.emit({ id = request.id, error = host.rejection })
            exit({ code = 1 })
            return
          end
          assert(request.params.git_config_cache_path == nil)
          host.emit({ id = request.id, result = { protocol_version = protocol_version,
            provider_registry = host.provider_registry } })
        elseif request.method == "git.initialize" then
          eq(request.params.cache_path, require("forge.git_config_cache").path())
          local response = { id = request.id, result = { state = "bypassed" } }
          if host.delay_git then host.git_reply = response else host.emit(response) end
        elseif request.method == "session.initialize" then
          host.initialize_params = request.params
          host.emit({ id = request.id, result = host.initial_session or {} })
        elseif request.method == "host.transport.consumed" then
          table.insert(host.acknowledgements, request.params)
        else
          on_request(request)
        end
      end,
    }
  end)
  return host
end

T["stopping closes stdin and still delivers buffered replies"] = function()
  local client = require("forge.client")
  local request, outcome, stopped
  local host = mock_host(function(received) request = received end)
  host.delay_exit = true
  client.session_events_subscribe(function(event, payload)
    if event == "host_stopped" then stopped = payload end
  end)
  client.request({ method = "repository.status.document", params = {} }, function(result, failure)
    outcome = { result = result, failure = failure }
  end)
  wait_until(function() return request end, "the status request was never sent")
  client.host_stop("Orchard closed")
  eq(host.input_closed, true)
  host.emit({ id = request.id, result = { revision = 1 } })
  host.stdout('{"id":')
  host.exit({ code = 0 })
  wait_until(function() return stopped end, "the host stop was never reported")
  eq(outcome, { result = { revision = 1 } })
  eq(stopped, { message = "Orchard closed", expected = true })
  eq(host.writes_after_close, 0)
end

T["acknowledges only the frames consumed in each batch"] = function()
  local client = require("forge.client")
  local host = mock_host(function() end)
  host.delay_git = true
  client.host_start(function(_, failure) assert(not failure) end)
  wait_until(function() return host.git_reply and #host.acknowledgements == 1 end, "missing initialization acknowledgement")
  host.emit(host.git_reply)
  wait_until(function() return #host.acknowledgements >= 2 end, "missing batch acknowledgement")
  eq(host.acknowledgements, { { frames = 1 }, { frames = 1 } })
end

T["explicit pruning reports partial cleanup and leaves the host running"] = function()
  local client = require("forge.client")
  local maintenance = require("forge.views.harness.history_maintenance")
  local notices, request = notify.capture(), nil
  local host = mock_host(function(received) request = received end)
  local started
  client.host_start(function() started = true end)
  wait_until(function() return started end, "host did not start")
  local generation = client.host_get_generation()
  maintenance.prune()
  wait_until(function() return request end, "prune did not reach the host")
  eq(request.method, "history.prune")
  host.emit({ id = request.id, result = {
    removed_versions = { 13 }, skipped_versions = { 14 }, removed_objects = vim.NIL, current_failure = vim.NIL,
    version_failures = { { version = 15, message = "Access denied" } },
  } })
  wait_until(function() return #notices > 0 end, "prune did not report a result")
  eq(notices:messages(), { "Removed history versions 13.\nCurrent history is in use. Object cleanup was deferred."
    .. "\nHistory versions still in use: 14.\nCould not prune history v15. Access denied" })
  eq({ host.launches, client.host_get_generation() }, { 1, generation })
end

T["pruning reports a current history error alongside reclaimed versions"] = function()
  local maintenance = require("forge.views.harness.history_maintenance")
  local notices, request = notify.capture(), nil
  local host = mock_host(function(received) request = received end)
  maintenance.prune()
  wait_until(function() return request end, "prune did not reach the host")
  host.emit({ id = request.id, result = {
    removed_versions = { 13 }, skipped_versions = {}, removed_objects = vim.NIL,
    version_failures = {}, current_failure = "History database is unreadable",
  } })
  wait_until(function() return #notices > 0 end, "prune did not report a result")
  eq(notices:messages(), { "Removed history versions 13.\nCould not prune current history. History database is unreadable" })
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

T["a rejected handshake reports the specific failure once"] = function()
  local client = require("forge.client")
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local host = mock_host(function(request) error("unexpected request " .. request.method) end)
  host.rejection = { code = "invalid_request", message = "Invalid orchard directory" }
  local failure, stopped
  client.session_events_subscribe(function(event, payload)
    if event == "host_stopped" then stopped = payload end
  end)
  client.host_start(function(_, err) failure = err end)
  wait_until(function() return stopped end, "rejected host did not exit")
  eq(failure, host.rejection.message)
  eq(stopped, { message = failure, expected = true })
  eq(diagnostics:messages(), {})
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
  local expire
  stub(vim.uv, "new_timer", function()
    return {
      start = function(_, _, _, callback) expire = callback end,
      is_closing = function() return false end,
      stop = function() end,
      close = function() end,
    }
  end)
  client.host_stop()
  expire()
end

T["forced_shutdown_reports_unix_kill_failure"] = function()
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local host = mock_host(function() end)
  host.delay_exit = true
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
  host.delay_exit = true
  stub(vim, "system", function(_, _, callback)
    callback({ code = 5, stderr = "  ", signal = 0 })
    return {}
  end)
  force_mock_host_shutdown(true)
  wait_until(function() return #diagnostics >= 2 end, "forced shutdown did not report the taskkill exit")
  eq(diagnostics:messages()[2], "Forge forced shutdown failed: taskkill exited with code 5 (signal 0)")
end

T["reconnect resumes live events after a sequence gap"] = function()
  local client = require("forge.client")
  local host = mock_host(function() end)
  local ready = false
  client.host_start(function(_, failure) assert(not failure) ready = true end)
  wait_until(function() return ready end, "mock host did not finish starting")
  local delivered = {}
  client.session_events_subscribe(function(name, payload, id)
    delivered[#delivered + 1] = { id, name, payload.revision }
  end)
  local function adopt(id, epoch, sequence)
    client.adopt_event_cursor({ session = { id = id }, live_publication = {
      epoch = epoch, sequence = sequence,
    } })
  end
  local function update(id, epoch, sequence, revision)
    host.emit({ session_id = id, event = "input_changed", payload = {
      revision = revision, _live_publication = { epoch = epoch, sequence = sequence },
    } })
  end

  adopt("orchard", "spring", 1)
  adopt("greenhouse", "summer", 0)
  update("orchard", "spring", 3, 3)
  update("orchard", "spring", 4, 4)
  update("greenhouse", "summer", 1, 1)
  wait_until(function() return #delivered >= 2 end, "session updates did not arrive")
  eq(delivered, {
    { "orchard", "state_invalidated" },
    { "greenhouse", "input_changed", 1 },
  })

  adopt("orchard", "spring", 3)
  eq(delivered[3], { "orchard", "input_changed", 4 })
  adopt("orchard", "autumn", 0)
  update("orchard", "spring", 5, 5)
  update("orchard", "autumn", 1, 6)
  wait_until(function() return delivered[#delivered][3] == 6 end, "new session update did not arrive")
  eq(#delivered, 4)
  eq(delivered[4], { "orchard", "input_changed", 6 })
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
  client.adopt_event_cursor({ session = { id = "orchard" },
    live_publication = { epoch = "orchard-owner", sequence = 1 }, timeline_revision = 0 })
  eq(delivered[3], { "state_invalidated", "orchard", true })
  client.adopt_event_cursor({ session = { id = "orchard" },
    live_publication = { epoch = "orchard-owner", sequence = 2 }, timeline_revision = 0 })
  eq(#delivered, 3)
  client.adopt_event_cursor({ session = { id = "meadow" },
    live_publication = { epoch = "meadow-owner", sequence = 0 }, timeline_revision = 3 })
  eq(#delivered, 3)
end

T["a large reply waits for its newline and gets one acknowledgement"] = function()
  local client = require("forge.client")
  local requests, replies = {}, {}
  local host = mock_host(function(request) requests[#requests + 1] = request.id end)
  for index = 1, 2 do
    client.request({ method = "repository.status.document", params = {} }, function(result, failure)
      replies[#replies + 1] = { index = index, result = result, failure = failure }
    end)
  end
  wait_until(function() return #requests == 2 end, "mock host did not receive both status requests")
  isolation.drain_scheduled_work()
  local acknowledgements = #host.acknowledgements

  -- Exceed the former 16 MiB limit and split a UTF-8 character across reads.
  local body = '苺 "quote"\\\n' .. string.rep("garden", 3 * 1024 * 1024)
  local line = vim.json.encode({ id = requests[1], result = { text = body } })
  local split = assert(line:find("苺", 1, true))
  local second = vim.json.encode({ id = requests[2], result = { revision = 2 } })
  host.stdout(second .. "\n" .. line:sub(1, split))
  host.stdout(line:sub(split + 1))
  wait_until(function() return #host.acknowledgements > acknowledgements end, "complete reply was not acknowledged")
  eq(replies, { { index = 2, result = { revision = 2 } } })
  eq(#host.acknowledgements, acknowledgements + 1)
  eq(host.acknowledgements[acknowledgements + 1], { frames = 1 })

  host.stdout("\n")
  wait_until(function() return #host.acknowledgements > acknowledgements + 1 end, "large reply was not acknowledged")
  eq(#replies, 2)
  eq(replies[2].index, 1)
  eq(replies[2].failure, nil)
  eq(replies[2].result.text == body, true)
  eq(#host.acknowledgements, acknowledgements + 2)
  eq(host.acknowledgements[acknowledgements + 2], { frames = 1 })
end

T["progress messages sharing a stdout chunk arrive before the final reply"] = function()
  local client = require("forge.client")
  local request
  local updates = {}
  local host = mock_host(function(received) request = received end)
  client.request({ method = "repository.status.document", params = {} }, function(result, failure)
    updates[#updates + 1] = failure or result.revision
  end, function(progress)
    updates[#updates + 1] = progress.phase
  end)
  wait_until(function() return request end, "mock host did not receive the request")
  local lines = {}
  for _, phase in ipairs({ "scan", "open" }) do
    lines[#lines + 1] = vim.json.encode({
      request_id = request.id, event = "repository.status.document.progress", payload = { phase = phase },
    })
  end
  host.stdout(table.concat(lines, "\n") .. "\n")
  wait_until(function() return #updates >= 2 end, "progress waited for the final reply")
  eq(updates, { "scan", "open" })
  host.emit({ id = request.id, result = { revision = 3 } })
  wait_until(function() return #updates >= 3 end, "final reply did not arrive")
  eq(updates, { "scan", "open", 3 })
end

T["an unconfirmed command reports an unknown outcome under its original identity"] = function()
  local client = require("forge.client")
  local requests, outcomes = {}, {}
  local host = mock_host(function(request) requests[#requests + 1] = request end)
  local params = { action = "plan", operation_id = "garden-plan", prompt = "Map the beds" }
  for index, code in ipairs({ "command_observation_lost", "result_encoding_failed" }) do
    client.request({ session_id = "garden", method = "session.active.command.apply", params = params },
      function(_, failure, detail) outcomes[#outcomes + 1] = { failure = failure, detail = detail } end)
    wait_until(function() return #requests == index end, "the plan command was never sent")
    eq(requests[index].params._command.id, "garden-plan")
    host.emit({ id = requests[index].id, error = { code = code, message = "Unconfirmed" } })
    wait_until(function() return #outcomes == index end, "the unconfirmed outcome did not arrive")
    isolation.drain_scheduled_work()
    eq(outcomes[index], { failure = "Unconfirmed", detail = { code = "outcome_unknown",
      cause_code = code, message = "Unconfirmed", operation_id = "garden-plan" } })
    eq(#requests, index)
  end
end

T["a host exit reports a pending command as unconfirmed exactly once"] = function()
  local client = require("forge.client")
  local request
  local host = mock_host(function(received) request = received end)
  local outcomes = {}
  client.request({ session_id = "garden", method = "session.active.rename", params = { name = "Orchard" } },
    function(_, failure, detail) outcomes[#outcomes + 1] = { failure = failure, detail = detail } end)
  wait_until(function() return request end, "the rename was never sent")
  host.exit({ code = 0 })
  wait_until(function() return #outcomes > 0 end, "the host exit left the rename pending")
  local restarted
  client.host_start(function() restarted = true end)
  wait_until(function() return restarted end, "the replacement host did not start")
  host.emit({ id = request.id, result = { name = "Orchard" } })
  isolation.drain_scheduled_work()
  eq(outcomes, { { failure = "Host stopped before the command result was confirmed",
    detail = { code = "outcome_unknown", operation_id = request.params._command.id } } })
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

T["a crash after stopping an idle client is reported as unexpected"] = function()
  local client = require("forge.client")
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local host = mock_host(function(request) error("unexpected request " .. request.method) end)
  client.host_stop("Orchard closed")
  local started, stopped
  client.host_start(function(result) started = result end)
  wait_until(function() return started end, "the host did not start")
  client.session_events_subscribe(function(event, payload)
    if event == "host_stopped" then stopped = payload end
  end)
  host.exit({ code = 3 })
  wait_until(function() return stopped end, "the crash was not reported")
  eq(stopped, { message = "Forge host stopped (exit 3)", expected = false })
  eq(diagnostics:messages(), { "Harness broker exited 3" })
end

T["a stopped startup cannot launch or answer the attempt that replaced it"] = function()
  local client = require("forge.client")
  local host = mock_host(function(request) error("unexpected request " .. request.method) end)
  local pending, outcomes, released = {}, {}, 0
  stub(require("forge.builder"), "acquire", function(_, callback) pending[#pending + 1] = callback end)
  client.host_start(function(_, failure) outcomes[#outcomes + 1] = failure or "started" end)
  client.host_start(function(_, failure) outcomes[#outcomes + 1] = failure or "started" end)
  client.host_stop("Orchard closed")
  eq(outcomes, { "Orchard closed", "Orchard closed" })
  client.host_start(function(_, failure) outcomes[#outcomes + 1] = failure or "started" end)
  pending[1]({ path = "old", release = function() released = released + 1 end })
  eq({ host.launches, released }, { 0, 1 })
  pending[2]({ path = "replacement", release = function() end })
  wait_until(function() return #outcomes == 3 end, "the replacement startup did not finish")
  eq({ host.launches, outcomes[3] }, { 1, "started" })
end

T["failed executable acquisition answers every caller and allows a retry"] = function()
  local client = require("forge.client")
  local host = mock_host(function(request) error("unexpected request " .. request.method) end)
  local acquire
  stub(require("forge.builder"), "acquire", function(_, callback) acquire = callback end)
  local outcomes = {}
  local function finished(_, failure) outcomes[#outcomes + 1] = failure or "started" end
  client.host_start(finished)
  client.host_start(finished)
  acquire(nil, "image unavailable")
  eq(outcomes, { "image unavailable", "image unavailable" })
  eq(host.launches, 0)
  client.host_start(finished)
  acquire({ path = "retry", release = function() end })
  wait_until(function() return #outcomes == 3 end, "retry did not finish")
  eq({ host.launches, outcomes[3] }, { 1, "started" })
end

T["startup refuses ordinary callers after sixty-four are waiting"] = function()
  local client = require("forge.client")
  mock_host(function(request) error("unexpected request " .. request.method) end)
  local locate
  stub(require("forge.builder"), "ensure", function(callback) locate = callback end)
  local started, refused = 0, {}
  local function finished(_, failure, detail)
    if failure then refused[#refused + 1] = detail.code else started = started + 1 end
  end
  for _ = 1, 66 do client.host_start(finished) end
  eq(refused, { "not_admitted" })
  client.host_start(finished, true)
  locate({ ok = true, path = "client-fixture" })
  wait_until(function() return started == 66 end, "waiting callers were not answered")
  eq(#refused, 1)
end

T["question answers carry their own identity and submission order"] = function()
  local client = require("forge.client")
  local requests = {}
  mock_host(function(request) requests[#requests + 1] = request end)
  for _, operation in ipairs({ "first-answer", "second-answer" }) do
    client.request({ session_id = "garden", method = "session.active.question.answer", params = {
      command = { operation_id = operation, question_id = "soil", revision = 1, action = { kind = "skip" } },
    } })
  end
  wait_until(function() return #requests == 2 end, "both answers were not sent")
  local first, second = requests[1].params, requests[2].params
  eq({ first._command.id, first.operation_id }, { "first-answer", "first-answer" })
  eq({ second._command.id, second.operation_id }, { "second-answer", "second-answer" })
  eq(first.answer_order[1], second.answer_order[1])
  assert(second.answer_order[2] > first.answer_order[2], "the second answer was not ordered after the first")
end

T["stopping the initial session offers it to the next open until it resumes"] = function()
  local client = require("forge.client")
  local host
  host = mock_host(function(request)
    host.emit({ id = request.id, result = request.method == "session.active.stop"
      and { stopped = request.session_id, runtime_epoch = "epoch-a" }
      or { session = { id = request.session_id }, runtime_epoch = "epoch-b" } })
  end)
  local function send(method, session_id)
    local completed
    client.request({ method = method, session_id = session_id }, function(_, failure)
      assert(not failure, failure)
      completed = true
    end)
    wait_until(function() return completed end, method .. " did not complete")
  end
  send("session.active.stop", "garden")
  eq(client.stopped_initial_session_id(), nil)
  host.initial_session = { session = { id = "garden" }, runtime_epoch = "epoch-a" }
  local opened
  client.session_initialize(function(result, failure)
    assert(not failure, failure)
    opened = result
  end)
  wait_until(function() return opened end, "the initial session did not open")
  send("session.active.stop", "meadow")
  eq(client.stopped_initial_session_id(), nil)
  send("session.active.stop", "garden")
  eq(client.stopped_initial_session_id(), "garden")
  send("session.resume", "garden")
  eq(client.stopped_initial_session_id(), nil)
end

return T
