local M = {}

---Script queued submissions and retain their receipts for repeated requests.
---@param state table
---@param client ScriptedClient
function M.new(state, client)
  local rpc = require("forge.rpc")
  local host = { revision = 0, messages = {}, operations = {}, requests = {} }
  local function position(id)
    for index, message in ipairs(host.messages) do if message.id == id then return index end end
  end
  client:handle(rpc.active.input_get, function(request)
    request:reply({ revision = host.revision, messages = vim.deepcopy(host.messages), suspended = false, execution_busy = false })
  end)
  client:handle(rpc.active.input_operation_get, function(request)
    request:reply(vim.deepcopy(host.operations[request.spec.params.id]))
  end)
  client:handle(rpc.active.input_apply, function(request)
    host.requests[#host.requests + 1] = request
  end)

  function host.flush()
    for _, request in ipairs(host.requests) do
      if not request.completed then
        local params = request.spec.params
        assert(params.action.kind == "submit", "expected an input submission")
        local message = vim.deepcopy(params.action.message)
        message.revision, message["delivery"] = 1, "queued"
        host.messages[#host.messages + 1] = message
        host.revision = host.revision + 1
        local receipt = { operation_id = params.id, revision = host.revision, upsert = { message }, removed = {}, suspended = false }
        host.operations[params.id] = vim.deepcopy(receipt)
        request:reply(vim.deepcopy(receipt))
      end
    end
  end
  ---Retract a message as the host does: retire its identity and keep its text as an unsent
  ---follow-up under a new identity, which the editor removes once its composer holds the text.
  ---@param id string
  function host.retract(id)
    local unsent = table.remove(host.messages, assert(position(id)))
    unsent.id, unsent.revision, unsent["delivery"], unsent.intent = "retracted:" .. id, 1, "failed", "queue"
    unsent.error = "Interrupted before the model replied. Retry to send it again."
    host.messages[#host.messages + 1] = unsent
    host.revision = host.revision + 1
    require("forge.views.harness.input_state").receive(state, { revision = host.revision, suspended = true,
      upsert = { vim.deepcopy(unsent) }, removed = { id }, retracted = id })
  end
  return host
end

return M
