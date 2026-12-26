local rpc = require("forge.rpc")
local client = require("forge.client")
local M = {}

---@type table<string, fun()>
local pending = {}

---@param event string
---@param payload table
---@param session_id string
---@param generation integer
function M.handle(event, payload, session_id, generation)
  if event == "lsp.cancel" then
    local cancel = pending[payload.id]
    pending[payload.id] = nil
    if cancel then cancel() end
    require("forge.lsp.rename").release(payload.id, false)
    return
  end
  if payload.mutation and payload.mutation.kind == "release" then
    require("forge.lsp.rename").release(payload.id, payload.mutation.committed == true)
    return
  end
  if pending[payload.id] then return end
  local function current()
    return client.host_get_generation() == generation and client.host_is_accepting()
  end
  if not current() then return end
  local function authorize(paths, receive)
    local allowed, index = {}, 1
    local function next_batch()
      if not current() then receive(nil, "editor connection changed") return end
      if index > #paths then receive(allowed) return end
      local batch = {}
      for _ = 1, 64 do
        if index > #paths then break end
        batch[#batch + 1] = paths[index]
        index = index + 1
      end
      rpc.active.lsp_authorize(session_id, { id = payload.id, paths = batch }, function(result, failure)
        if failure then receive(nil, failure) return end
        for path, permitted in pairs(result) do allowed[path] = permitted end
        next_batch()
      end)
    end
    next_batch()
  end
  local completed = false
  local function analyze(path, contents, receive)
    if not current() then receive(nil, "editor connection changed") return end
    rpc.active.lsp_analyze(session_id, { id = payload.id, path = path, source = contents }, receive)
  end
  local function respond(result, failure)
    completed = true
    pending[payload.id] = nil
    if not current() then require("forge.lsp.rename").release(payload.id, false) return end
    rpc.active.lsp_respond(session_id, { id = payload.id, result = result, failure = failure }, function(_, response_error)
      if not response_error then return end
      if payload.mutation and not failure then
        require("forge.lsp.rename").release(payload.id, false)
      elseif not response_error:find("no longer active", 1, true) then
        require("forge.infra.notifications").error(response_error, "Harness LSP")
      end
    end)
  end
  local cancel
  if payload.mutation then
    cancel = require("forge.lsp.rename").prepare(payload.id, payload.workspace, payload.mutation, authorize, analyze, respond)
  else
    cancel = require("forge.lsp.query").request(payload.workspace, payload.arguments, authorize, analyze, respond)
  end
  if not completed then pending[payload.id] = cancel end
end

function M.close()
  local rename = package.loaded["forge.lsp.rename"]
  if rename then rename.close() end
  local active = pending
  pending = {}
  for _, cancel in pairs(active) do cancel() end
  local startup = package.loaded["forge.lsp.startup"]
  if startup then startup.close() end
end

--- Route editor LSP work from the client and retire it when the host closes.
function M.install()
  client.register_lsp(M.handle, M.close)
end

return M
