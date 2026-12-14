local M = {}
local client = require("forge.client")
local rpc = require("forge.rpc")
local picker = require("forge.views.picker")
local notifications = require("forge.infra.notifications")
local diagnostic = require("forge.views.harness.diagnostic")

---@class ForgeHarnessActiveTask
---@field id string
---@field kind 'goal'|'plan'|'implement'
---@field revision string
---@field phase 'draft'|'review'|'implement'|'work'
---@field status string
---@field auto_accept_plan boolean
---@field goal? {objective:string, state:string}
---@field plan? {paused:boolean, artifact:{id:string, title:string, state:string}}
---@field execution? {title:string, record:{plan_id:string, state:string}}

---@param state table
---@return ForgeHarnessActiveTask?
function M.current(state)
  local task = state.session and state.session.active_task
  return task ~= vim.NIL and task or nil
end

---@param task ForgeHarnessActiveTask
---@return string
function M.status(task)
  return task.status
end

---@param task ForgeHarnessActiveTask
---@return string
function M.phase(task)
  return task.phase
end

---@param task ForgeHarnessActiveTask
---@param turn_pending? boolean a provider turn is running, the host hands off to the next one, or
---  a compaction holds a turn that runs after it (`activity.turn_awaited`)
---@return string
function M.label(task, turn_pending)
  local phase = M.phase(task)
  -- A planning turn may resubmit its plan before it ends, so a submission becomes the one to
  -- review only once the turn that made it settles and no successor, such as the execution an
  -- automatic acceptance starts, is about to replace it.
  if task.kind == "plan" and phase == "review" and turn_pending then phase = "draft" end
  local label = task.kind == phase and task.kind or task.kind .. " · " .. phase
  local status = M.status(task)
  if status ~= "running" and status ~= "waiting" then label = label .. " · " .. status end
  return label
end

---Tell the user how to carry out a plan acceptance the host only recorded.
---
---An acceptance made while the task is paused keeps the pause. Once no review or acceptance
---question remains to answer, the user resumes the task to execute the accepted plan.
---@param state table
---@param elicitation? table the question set still open after the acceptance or its last answer
---@return boolean reported
function M.report_recorded_acceptance(state, elicitation)
  local task = M.current(state)
  if elicitation == vim.NIL then elicitation = nil end
  if not task or task.status ~= "paused" or (elicitation
    and (elicitation.owner == "plan_review" or elicitation.owner == "plan_acceptance")) then return false end
  notifications.info("Plan acceptance recorded. The task is paused; run /task resume to execute.", "ForgePlanReview")
  return true
end

---@param task ForgeHarnessActiveTask
---@return string
function M.title(task)
  if task.kind == "goal" then return task.goal.objective end
  if task.kind == "implement" then return task.execution.title end
  return task.plan.artifact.title
end

local task_method = {
  goal = rpc.active.goal_set, pause = rpc.active.goal_pause, resume = rpc.active.goal_resume,
  clear = rpc.active.goal_clear, execute = rpc.active.plan_accept,
}

---Only commands from the displayed owner can mark its committed policy as pending.
---@param state ForgeHarnessPresentationState
---@return boolean
function M.permission_pending(state)
  local pending = state.pending_permission
  return pending ~= nil and state.session ~= nil and pending.session_id == state.session.id
    and pending.runtime_epoch == state.runtime_epoch and pending.generation == client.host_get_generation()
end

---@param state table
---@param action table
---@param refresh fun()
---@param settled fun(failure: string?, background: boolean?, detail: table?) `detail` carries the
---  host's structured error, whose `code` tells a committed change from a rejected one.
---@param method? function
function M.transition(state, action, refresh, settled, method)
  if state.host_error then settled(state.host_error) return end
  local session_id, generation = state.session.id, client.host_get_generation()
  action = vim.deepcopy(action)
  action.operation_id = require("forge.command").identity()
  local pending
  if action.action == "permission" then
    if not M.permission_pending(state) then
      state.pending_permission = {
        session_id = session_id, generation = generation, runtime_epoch = state.runtime_epoch, by_id = {},
      }
    end
    pending = state.pending_permission
    pending.by_id[action.operation_id] = true
  end
  if action.action == "pause" and state.input then state.input.pause_operation_id = action.operation_id end
  method = method or task_method[action.action] or rpc.active.command_apply
  if task_method[action.action] == method or method == rpc.active.permission_set or method == rpc.active.compact then
    action.action = nil
  end
  method(session_id, action, function(result, failure, detail)
    if not state.session or state.session.id ~= session_id or client.host_get_generation() ~= generation
      or pending and (state.pending_permission ~= pending or pending.runtime_epoch ~= state.runtime_epoch) then
      settled(failure or "The session changed before command completion", true)
      return
    end
    if pending then
      pending.by_id[action.operation_id] = nil
      if not next(pending.by_id) then state.pending_permission = nil end
    end
    if detail and detail.code == "task_handoff_stopped" then
      settled(nil, nil, detail)
      refresh()
      return
    end
    if detail and detail.code == "task_preparation_stopped" then
      settled(failure or "Task preparation stopped", nil, detail)
      refresh()
      return
    end
    if not failure and not result then failure = "Task command returned no result" end
    -- The task waits for the user rather than failing; the caller opens the pending question.
    if detail and detail.code == "task_awaiting_answer" then
      notifications.info(failure or "The plan is waiting for your answer", "Harness task")
      settled(failure, nil, detail)
      refresh()
      return
    end
    if failure then
      diagnostic.set(state, "execution_notice", failure, { owner = action.operation_id,
        category = detail and detail.code or "command", severity = "error" })
      notifications.error(failure, "Harness task")
    end
    settled(failure, nil, detail)
    refresh()
  end)
end

---@param host table
---@param title string
---@param options table[]
---@param select fun(value: table)
local function choose(host, title, options, select)
  picker.open({ owner = "harness-task", host = host,
    page_list = { { id = "task", title = title, option_list = options, empty_message = "No matching tasks or plans in this conversation." } },
    on_confirm = function(result) select(result.option.value) end,
  })
end

---@param state table
---@param host table
---@param transition fun(action: table)
function M.open(state, host, transition)
  local task = M.current(state)
  if not task then
    M.plans(state, host, false, transition)
    return
  end
  local status = M.status(task)
  local options = {}
  if status == "running" or status == "waiting" then
    options[#options + 1] = { label = "Pause task", detail = M.phase(task), value = { action = "pause" } }
  else
    options[#options + 1] = { label = "Resume task", detail = M.phase(task), value = { action = "resume" } }
  end
  options[#options + 1] = { label = "Clear task", detail = M.title(task), value = { action = "clear" } }
  choose(host, M.title(task), options, transition)
end

local function task_plan_id(task)
  return task and (task.plan and task.plan.artifact.id or task.execution and task.execution.record.plan_id)
end

local function can_implement(plan)
  return plan.revision_count > 0 and (plan.state == "awaiting_review" or plan.state == "accepted")
end

local function plan_actions(plan, task)
  local options = {}
  if task_plan_id(task) == plan.id and (task.status == "paused" or task.status == "blocked") then
    options[#options + 1] = { label = "Resume task", detail = M.phase(task), value = { action = "resume" } }
  elseif can_implement(plan) then
    options[#options + 1] = { label = "Start implementation", detail = "Use the submitted revision",
      value = { action = "execute", plan_id = plan.id, digest = plan.digest } }
  end
  if plan.state == "cancelled" then
    options[#options + 1] = { label = "Reopen draft", detail = "Start a new task from the saved design",
      value = { action = "fork", plan_id = plan.id } }
  else
    if plan.state ~= "accepted" and plan.state ~= "rejected" and task_plan_id(task) ~= plan.id then
      options[#options + 1] = { label = "Start planning task", detail = "Use this saved design",
        value = { action = "attach_plan", plan_id = plan.id } }
    end
    options[#options + 1] = { label = "Fork plan", detail = "Reassess this design against the repository",
      value = { action = "fork", plan_id = plan.id } }
  end
  return options
end

---@param state table
---@param host table
---@param execute boolean
---@param transition fun(action: table)
function M.plans(state, host, execute, transition)
  local session_id = state.session.id
  rpc.session.plan_list(session_id, {}, function(result, failure)
    if failure then notifications.error(failure, "Harness plans") return end
    if not state.session or state.session.id ~= session_id then return end
    local options = {}
    for _, plan in ipairs(result or {}) do
      if not execute or can_implement(plan) then
        options[#options + 1] = { label = plan.title, detail = plan.state, value = plan }
      end
    end
    choose(host, execute and "Execute Plan" or "Plans", options, function(plan)
      local task = M.current(state)
      local task_id, revision = task and task.id, task and task.revision
      local function apply(action)
        if not state.session or state.session.id ~= session_id then return end
        local current = M.current(state)
        if (current and current.id) ~= task_id or (current and current.revision) ~= revision then
          notifications.warn("The active task changed. Reopen the plan picker.", "Harness plans")
          return
        end
        transition(action)
      end
      local function select(action)
        if task and action.action ~= "resume" and task.status ~= "complete" and task.status ~= "cancelled"
          and not (action.action == "execute" and task.kind == "plan" and task_plan_id(task) == plan.id)
        then
          choose(host, "Replace unfinished task?", {
            { label = "Keep current task", detail = M.title(task), value = {} },
            { label = "Replace " .. M.title(task), detail = "Continue with " .. plan.title, value = action },
          }, function(confirmed)
            if confirmed.action then apply(confirmed) end
          end)
        else
          apply(action)
        end
      end
      if execute then
        select({ action = "execute", plan_id = plan.id, digest = plan.digest })
      else
        choose(host, plan.title, plan_actions(plan, task), select)
      end
    end)
  end)
end

---@param host table
---@param select fun(kind: string)
function M.new(host, select)
  choose(host, "New Task", {
    { label = "Plan", value = "plan" }, { label = "Implement", value = "implement" }, { label = "Goal", value = "goal" },
  }, select)
end

return M
