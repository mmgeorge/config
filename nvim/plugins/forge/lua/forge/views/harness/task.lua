local M = {}
local client = require("forge.client")
local rpc = require("forge.rpc")
local picker = require("forge.views.picker")
local notifications = require("forge.infra.notifications")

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
---@param turn_pending? boolean a provider turn is running, the host hands off to the next one, or
---  a compaction holds a turn that runs after it (`activity.turn_awaited`)
---@return string
function M.label(task, turn_pending)
  local phase = task.phase
  -- A planning turn may resubmit its plan before it ends, so a submission becomes the one to
  -- review only once the turn that made it settles and no successor, such as the execution an
  -- automatic acceptance starts, is about to replace it.
  if task.kind == "plan" and phase == "review" and turn_pending then phase = "draft" end
  local label = task.kind == phase and task.kind or task.kind .. " · " .. phase
  local status = task.status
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

---Only commands from the displayed owner can mark its committed policy as pending.
---@param state ForgeHarnessPresentationState
---@return boolean
function M.permission_pending(state)
  local pending = state.pending_permission
  return pending ~= nil and state.session ~= nil and pending.session_id == state.session.id
    and pending.runtime_epoch == state.runtime_epoch and pending.generation == client.host_get_generation()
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
  local status = task.status
  local options = {}
  if status == "running" or status == "waiting" then
    options[#options + 1] = { label = "Pause task", detail = task.phase, value = { action = "pause" } }
  else
    options[#options + 1] = { label = "Resume task", detail = task.phase, value = { action = "resume" } }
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
    options[#options + 1] = { label = "Resume task", detail = task.phase, value = { action = "resume" } }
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
