---Bind a method once. The client owns admission, command recovery and event ordering.
local client = require("forge.client")
local names = require("forge.rpc.method")
local contract = require("forge.event_contract")

---@class ForgeRpcError
---@field code string
---@field message string
---@field operation_id? string
---@field data? table

---@param method string
---@return function
local function bind(method)
  local policy = contract.method_policy(method)
  if policy.session_context == "none" then
    return function(params, callback, progress)
      return client.request({ method = method, params = params }, callback, progress)
    end
  end
  return function(session_id, params, callback, progress)
    return client.request({
      method = method, session_id = session_id, params = params,
    }, callback, progress)
  end
end

return function(method)
  local operation = bind(method)
  names[operation] = method
  return operation
end
