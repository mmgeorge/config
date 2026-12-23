local M = {}

local aliases = {
  ["session.active.check.editing.set"] = true,
  ["session.active.check.override"] = true,
  ["session.active.compact"] = true,
  ["session.active.configure"] = true,
  ["session.active.exchange.rollback.apply"] = true,
  ["session.active.exchange.rollback.prepare"] = true,
  ["session.active.goal.clear"] = true,
  ["session.active.goal.pause"] = true,
  ["session.active.goal.resume"] = true,
  ["session.active.goal.set"] = true,
  ["session.active.input.apply"] = true,
  ["session.active.permission.set"] = true,
  ["session.active.plan.accept"] = true,
  ["session.active.plan.cancel"] = true,
  ["session.active.plan.changes.request"] = true,
  ["session.active.plan.check.update"] = true,
  ["session.active.plan.entity.rename"] = true,
  ["session.active.plan.test.delete"] = true,
  ["session.active.prompt.submit"] = true,
  ["session.active.question.continue"] = true,
  ["session.active.tui_test.toggle"] = true,
  ["session.active.turn.cancel"] = true,
  ["session.active.turn.steer"] = true,
}

local command_actions = {
  attach_plan = true,
  cancel = true,
  cancel_plan = true,
  clear = true,
  compact = true,
  configure = true,
  continue = true,
  execute = true,
  fork = true,
  goal = true,
  pause = true,
  permission = true,
  plan = true,
  plan_accept = true,
  replan = true,
  request_changes = true,
  resume = true,
  stop = true,
  undo = true,
}

---Recognize legacy lifecycle aliases without interpreting provider or workflow state.
---@param spec ForgeRequestSpec
---@return boolean
function M.is_legacy_command(spec)
  if type(spec) ~= "table" or not spec.session_id then return false end
  if spec.params ~= nil and type(spec.params) ~= "table" then return false end
  local action = spec.params and spec.params.action
  if spec.method == "session.active.command.apply" then return command_actions[action] == true end
  if spec.method == "session.active.exchange.recovery" then return action == "continue" or action == "undo" end
  return aliases[spec.method] == true
end

return M
