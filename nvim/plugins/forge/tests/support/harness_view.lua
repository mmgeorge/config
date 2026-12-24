local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")

local M = {}

local function snapshot(document, text)
  return { document = document, revision = 0, block = { { id = "body", text = type(text) == "table" and text or { text },
    metadata = { target = {}, decoration = {}, editable_region = {} } } } }
end

---Attach the real Harness view to a retained session before its initial snapshot.
function M.attach()
  require("forge.views.harness")
  local host = mock_client.new()
  local rpc = require("forge.rpc")
  require("forge.shared.prompt").setup_controls(require("forge.views.harness.commands").prompt_controls)
  local state = require("forge.session").harness
  local fixture = {
    host = host, sync_count = 0, model_source = {}, initial = {},
    goal_request = {}, status_thought_request = {}, configuration_request = {},
    input_requests = {},
    snapshot = snapshot,
  }
  stub(package.loaded, "blink.cmp", { hide = function() fixture.suggestions_visible = false end })
  local host_status, status_revision = { "Idle" }, 0
  function fixture.publish_status(lines)
    host_status, status_revision = lines, status_revision + 1
    state.transcript_view.sync()
  end
  function fixture.status_has(text)
    return buffer.text(state.transcript_view.status_view.buffer):find(text, 1, true) ~= nil
  end
  local function handle(operation, handler)
    host:handle(operation, function(request)
      assert(request.spec.session_id == "editor-session")
      handler(request, request.spec.params or {})
    end)
  end

  host:handle(rpc.text_initialize, function(request)
    request:reply({ profile = request.spec.params.profile, profile_revision = 1 })
  end)
  handle(rpc.active.input_get, function(request)
    request:reply({ revision = state.input and state.input.revision or 0, messages = {}, suspended = false })
  end)
  handle(rpc.active.input_apply, function(request, params)
    fixture.input_requests[#fixture.input_requests + 1] = request.spec
    fixture.submitted, fixture.submission = params, request
  end)
  handle(rpc.active.turn_cancel, function(request)
    fixture.input_requests[#fixture.input_requests + 1] = request.spec
    fixture.cancellation = request
  end)
  handle(rpc.active.configure, function(request, params)
    local requests = type(params.status_thoughts) == "boolean" and fixture.status_thought_request or fixture.configuration_request
    requests[#requests + 1] = request
  end)
  for _, operation in ipairs({ rpc.active.command_apply, rpc.active.goal_clear, rpc.active.goal_pause,
    rpc.active.goal_resume, rpc.active.goal_set }) do
    handle(operation, function(request) fixture.goal_request[#fixture.goal_request + 1] = request end)
  end
  handle(rpc.active.health_get, function(request) request:reply({ responsive = true }) end)
  handle(rpc.active.state_get, function(request) request:reply({ session = state.session }) end)
  handle(rpc.active.prompt_history_record, function(request)
    vim.schedule(function() request:reply({ recorded = true }) end)
  end)
  handle(rpc.active.provider_model_list, function(request) request:reply(fixture.model_source) end)
  handle(rpc.active.document, function(request, params)
    local result
    if params.operation == "open" then
      fixture.initial[#fixture.initial + 1] = params
      result = { transcript = snapshot(params.document, "Native transcript"), status = snapshot(params.document .. ":status", "Idle") }
    elseif params.operation == "navigate_prompt" then
      fixture.navigated = params.input
      result = { anchor = { block = "body", position = { row = 0, column = 0 } } }
    elseif fixture.agent_timeline_fixture and params.operation == "input" then
      result = { kind = "agent", run_id = "child" }
    elseif fixture.agent_timeline_fixture and params.operation == "select_agent" then
      fixture.staged_response = fixture.agent_timeline_fixture(params.document, params.run_id == "child")
      result = {}
    elseif params.operation == "sync" then
      fixture.sync_count = fixture.sync_count + 1
      result = fixture.staged_response and { snapshot = fixture.staged_response } or { patch = {} }
      result.exchange_speed = fixture.exchange_speed
      result.status = snapshot(params.document .. ":status", host_status)
      result.status.revision = status_revision
      fixture.staged_response = nil
    else
      result = { patch = {} }
    end
    vim.schedule(function() request:reply(result) end)
  end)

  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab =
    require("forge.views.harness.layout").open("editor-session")
  state.session = { id = "editor-session", provider = "mock", provider_label = "Mock CLI", model = "mock",
    resolved_model = "mock", approval_mode = "ask" }
  buffer.set(state.composer_buf, { "native draft" })
  state.initial_snapshot_pending = true
  require("forge.views.harness.session_sync").attach(require("forge.session").harness, require("forge.views.harness.commands").bind)
  require("forge.views.harness.winbar").render()
  return state, fixture
end

---Apply the first retained snapshot and wait for the transcript and status views.
function M.activate(state)
  require("forge.views.harness.session_sync").activate_snapshot({ session = state.session, access_abbreviation = "rxwx" })
  wait_until(function() return state.transcript_view and state.transcript_view.ready end, "Harness presentation did not become ready")
end

---Open a synchronized Harness view with its scripted client and fixtures.
function M.open()
  local state, fixture = M.attach()
  M.activate(state)
  return state, fixture
end

return M
