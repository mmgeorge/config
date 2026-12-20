---Active input operations shared by the composer, discussions and Status.
local rpc = require("forge.rpc")
local command = require("forge.command")
local M = {}

---@class ForgeInputOperation
---@field id string Operation identity reused after an uncertain outcome.
---@field control_revision integer
---@field after_control? string
---@field action {kind:string, message?:table}
---@field target? table

---@param session_id string
---@param callback fun(result:ForgeInputSnapshot?, failure:string?, detail:ForgeRpcError?)
function M.get(session_id, callback)
  return rpc.active.input_get(session_id, {}, callback)
end

---Capture the action and control fence once so a retry can reuse both identities.
---@param queue {control_revision:integer, pause_operation_id?:string}
---@param action {kind:string, message?:table}
---@param target? table
---@param id? string
---@return ForgeInputOperation
function M.operation(queue, action, target, id)
  return {
    id = id or command.identity(), control_revision = queue.control_revision,
    after_control = queue.pause_operation_id, action = vim.deepcopy(action),
    target = target and vim.deepcopy(target),
  }
end

---@param session_id string
---@param operation ForgeInputOperation
---@param callback fun(result:ForgeInputUpdate?, failure:string?, detail:ForgeRpcError?)
function M.apply(session_id, operation, callback)
  return rpc.active.input_apply(session_id, operation, callback)
end

return M
