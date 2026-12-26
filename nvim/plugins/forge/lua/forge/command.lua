local M = {}
local sequence = 0
local writer = tostring(vim.fn.getpid()) .. ":" .. tostring(vim.uv.hrtime())

---Create an identity that correlates one command with its reply.
---@return string
function M.identity()
  sequence = sequence + 1
  return ("command:%s:%s:%s"):format(vim.fn.getpid(), vim.uv.hrtime(), sequence)
end

---@class ForgeInputOperation
---@field id string Operation identity reused after an uncertain outcome.
---@field control_revision integer
---@field after_control? string
---@field action {kind:string, message?:table}
---@field target? table

---Capture the action and control fence once so a retry can reuse both identities.
---@param queue {control_revision:integer, pause_operation_id?:string}
---@param action {kind:string, message?:table}
---@param target? table
---@param id? string
---@return ForgeInputOperation
function M.input_request(queue, action, target, id)
  return {
    id = id or M.identity(), control_revision = queue.control_revision,
    after_control = queue.pause_operation_id, action = vim.deepcopy(action),
    target = target and vim.deepcopy(target),
  }
end

---Bind a command's parameters to its identity and the session's current host.
---@param session_id string
---@param method string
---@param params? table
---@return table params
---@return string identity
function M.envelope(session_id, method, params)
  local request = vim.tbl_extend("force", {}, params or {})
  local identity = request.operation_id
    or type(request.command) == "table" and request.command.operation_id
    or method == "session.active.input.apply" and request.id or M.identity()
  local state = require("forge.session").harness_by_id[session_id]
  request._command = { id = identity, runtime_epoch = state and state.runtime_epoch or nil }
  if method == "session.active.question.answer" then
    request.operation_id = identity
    sequence = sequence + 1
    request.answer_order = { writer, sequence }
  end
  return request, identity
end

return M
