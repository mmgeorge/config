local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local recording_directory = vim.fs.abspath("nvim/plugins/forge/tests/fixtures/protocol")

local mock_client = {}

---Decode a fresh copy as the transport does, so a case can supply its own document and session identities.
---@param name string File name including .json
---@return table
function mock_client.recording(name)
  local path = vim.fs.joinpath(recording_directory, name)
  return assert(require("forge.json").decode_table(table.concat(vim.fn.readfile(path), "\n"), true))
end

---Build a coherent opening response using the requested document identity.
---@param params table
---@param result table
---@param transcript? table
---@param status? table
---@return table
function mock_client.attachment(params, result, transcript, status)
  local requested = assert(params.attachment)
  local attached = vim.deepcopy(result)
  attached.attachment = {
    request_id = requested.request_id, execution_ready = true,
    input = { revision = 0, messages = {}, suspended = false },
    document = { transcript = transcript or { document = requested.document_id, revision = 0, block = {} },
      status = status or { document = requested.document_id .. ":status", revision = 0, block = {} } },
  }
  return attached
end

---@class ScriptedRequest
---@field id integer
---@field spec ForgeRequestSpec
---@field completed boolean
---@field taken boolean
---@field private receive function?
---@field private report function?
local Request = {}
Request.__index = Request

---@param value any
---@return any
local function without_nulls(value)
  if value == vim.NIL then return nil end
  if type(value) == "table" then require("forge.json").normalize(value) end
  return value
end

local function ensure_pending(request)
  assert(not request.completed, ("request %d (%s) already completed"):format(request.id, request.spec.method))
end

---Deliver a result with null object fields absent, as the transport decodes them.
---@param value any
function Request:reply(value)
  ensure_pending(self)
  self.completed = true
  if self.receive then self.receive(without_nulls(value)) end
end

---@param message string
---@param detail? table
function Request:fail(message, detail)
  ensure_pending(self)
  self.completed = true
  if self.receive then self.receive(nil, message, detail) end
end

---@param payload table
function Request:progress(payload)
  ensure_pending(self)
  assert(self.report, "no progress callback for " .. self.spec.method)(payload)
end

---@alias MockOperation string|function
---@class ScriptedClient
---@field requests ScriptedRequest[]
---@field routes table<string, fun(request: ScriptedRequest)>
---@field subscribers table[]
---@field generation integer
---@field connected boolean
local Client = {}
Client.__index = Client

local function method_name(operation)
  if type(operation) == "string" then return operation end
  return require("forge.rpc").method_name(operation)
end

---A handler sends the response and can keep the request for a later reply.
---@param operation MockOperation
---@param handler fun(request: ScriptedRequest)
function Client:handle(operation, handler)
  self.routes[method_name(operation)] = handler
end

---@param operation MockOperation
---@param value any
function Client:respond(operation, value)
  self:handle(operation, function(request) request:reply(vim.deepcopy(value)) end)
end

---@param operation MockOperation
function Client:defer(operation)
  self:handle(operation, function() end)
end

---Claim the oldest unclaimed pending call. Pump the editor for scheduled mappings.
---@param operation MockOperation
---@return ScriptedRequest
function Client:take(operation)
  local method = method_name(operation)
  local selected
  wait_until(function()
    for _, request in ipairs(self.requests) do
      if request.spec.method == method and not request.taken and not request.completed then
        selected = request
        return true
      end
    end
  end, "no pending request for " .. method)
  selected.taken = true
  return selected
end

---Inspect the whole request history, including calls that have already completed.
---@param operation MockOperation
function Client:expect_no_request(operation)
  local method = method_name(operation)
  for _, request in ipairs(self.requests) do
    assert(request.spec.method ~= method, "unexpected request for " .. method .. " at #" .. request.id)
  end
end

local function subscribe(client, document, callback)
  local subscription = { document = document, callback = callback }
  client.subscribers[#client.subscribers + 1] = subscription
  return function() subscription.callback = nil end
end

---@param event string
---@param payload table
---@param session_id? string
function Client:publish(event, payload, session_id)
  for index = 1, #self.subscribers do
    local subscriber = self.subscribers[index]
    if subscriber.callback and not subscriber.document then
      subscriber.callback(event, payload, session_id)
    end
  end
end

---@param document string
---@param event string
---@param update table
function Client:publish_document(document, event, update)
  for index = 1, #self.subscribers do
    local subscriber = self.subscribers[index]
    if subscriber.callback and subscriber.document and (document == "" or subscriber.document == document) then
      subscriber.callback(event, update, self.generation)
    end
  end
end

---Match the client's stop notification before failing outstanding calls.
---@param reason? string
function Client:disconnect(reason)
  if not self.connected then return end
  self.connected = false
  reason = reason or "Forge host stopped"
  local count = #self.requests
  self:publish("host_stopped", { message = reason, expected = false })
  for index = 1, count do
    local request = self.requests[index]
    if not request.completed then
      request:fail(reason, { code = "outcome_unknown", request_id = index, method = request.spec.method })
    end
  end
end

function Client:reconnect()
  assert(not self.connected, "mock client is already connected")
  self.generation = self.generation + 1
  self.connected = true
end

---Install after entering a mini.test case. No default RPC responses or domain state.
---@param options? {wrap_callback?: fun(callback: function): function} Encode document responses at the client boundary.
---@return ScriptedClient
function mock_client.new(options)
  local client = require("forge.client")
  local host = setmetatable({
    requests = {}, routes = {}, subscribers = {}, generation = 1, connected = true,
  }, Client)
  local case = require("mini.test").current.case
  stub(client, "host_get_generation", function() return host.generation end)
  stub(client, "host_is_accepting", function() return host.connected end)
  stub(client, "host_start", function(callback)
    if not host.connected then host:reconnect() end
    if callback then callback({ generation = host.generation }) end
  end)
  stub(client, "host_stop", function(reason, callback)
    host:disconnect(reason)
    if callback then callback() end
  end)
  stub(client, "session_events_subscribe", function(callback) return subscribe(host, nil, callback) end)
  stub(client, "document_events_subscribe", function(document, callback) return subscribe(host, document, callback) end)
  stub(client, "request", function(spec, callback, progress)
    if callback and options and options.wrap_callback then callback = options.wrap_callback(callback) end
    local request = setmetatable({
      id = #host.requests + 1, spec = vim.deepcopy(spec), receive = callback, report = progress,
      completed = false, taken = false,
    }, Request)
    host.requests[request.id] = request
    if not host.connected then
      request:fail("Forge host stopped", { code = "not_admitted", method = spec.method })
      return
    end
    local handler = host.routes[spec.method]
    local ok, failure = xpcall(function()
      assert(handler, "unexpected client request " .. spec.method)(request)
    end, debug.traceback)
    if not ok then
      -- Scheduled editor callbacks can swallow an error before mini.test sees it.
      if case and case.exec then table.insert(case.exec.fails, failure) end
      error(failure, 0)
    end
    return request.id
  end)
  return host
end

return mock_client
