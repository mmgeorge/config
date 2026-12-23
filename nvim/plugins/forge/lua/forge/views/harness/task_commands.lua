local attachment = require("forge.shared.prompt.attachment")
local client = require("forge.client")
local composer_draft = require("forge.views.harness.composer")
local diagnostic = require("forge.views.harness.diagnostic")
local notifications = require("forge.infra.notifications")
local prompt_submission = require("forge.views.harness.prompt_submission")
local rpc = require("forge.rpc")
local session = require("forge.session")
local session_sync = require("forge.views.harness.session_sync")
local task_control = require("forge.views.harness.task")
local winbar = require("forge.views.harness.winbar")

local M = {}

local task_method = {
  goal = rpc.active.goal_set, pause = rpc.active.goal_pause, resume = rpc.active.goal_resume,
  clear = rpc.active.goal_clear, execute = rpc.active.plan_accept,
}

function M.compact(completed)
  local capability = session.harness.capability
  if not capability or capability.native_compact ~= true then
    notifications.warn("The current provider does not support manual context compaction", "ForgeHarness")
    return
  end
  M.apply({ action = "compact" }, nil, completed, rpc.active.compact)
end

---Send a task command and settle any composer draft it consumed.
---@param action table
---@param submitted_text? string
---@param completed? fun(success: boolean, failure?: string)
---@param method? function
---@param target_state? ForgeHarnessPresentationState
function M.apply(action, submitted_text, completed, method, target_state)
  local state = target_state or session.harness
  local host_error = state.host_error
  if host_error then notifications.error(state.execution_notice or host_error, "Harness task") return end
  if not state.session then prompt_submission.report_uninitialized(state, "Harness task") return end
  action = vim.deepcopy(action)
  local restore_draft
  if submitted_text then
    local buffer = state.composer_buf
    ---@cast buffer integer
    local selected = attachment.capture(buffer).attachments
    -- Resume and plan review reject attachment metadata.
    if (action.action == "plan" or action.action == "goal") and #selected > 0 then
      action.attachments = selected
    end
    if composer_draft.trimmed_text(buffer) == vim.trim(submitted_text) then
      composer_draft.dismiss_completion(buffer)
      restore_draft = composer_draft.take(buffer,
        vim.api.nvim_buf_get_lines(buffer, 0, -1, false), selected,
        function() return session.harness == state and state.composer_buf == buffer end)
    end
  end
  local session_id, generation = state.session.id, client.host_get_generation()
  local operation_id = require("forge.command").identity()
  action.operation_id = operation_id
  local permission = action.action == "permission"
  local pending
  if permission then
    if not task_control.permission_pending(state) then
      state.pending_permission = {
        session_id = session_id, generation = generation, runtime_epoch = state.runtime_epoch, by_id = {},
      }
    end
    pending = state.pending_permission
    pending.by_id[operation_id] = true
  end
  if action.action == "pause" and state.input then state.input.pause_operation_id = operation_id end
  local dedicated = task_method[action.action]
  method = method or dedicated or rpc.active.command_apply
  if method == dedicated or method == rpc.active.permission_set or method == rpc.active.compact then
    action.action = nil
  end
  method(session_id, action, function(result, failure, detail)
    if not state.session or state.session.id ~= session_id or client.host_get_generation() ~= generation
      or pending and (state.pending_permission ~= pending or pending.runtime_epoch ~= state.runtime_epoch) then
      if restore_draft then restore_draft() end
      if completed then completed(false, failure or "The session changed before command completion") end
      return
    end
    if pending then
      pending.by_id[operation_id] = nil
      if not next(pending.by_id) then state.pending_permission = nil end
    end
    local code = detail and detail.code
    if code == "task_handoff_stopped" then
      failure = nil
    elseif code == "task_preparation_stopped" then
      failure = failure or "Task preparation stopped"
    else
      if not failure and not result then failure = "Task command returned no result" end
      if code == "task_awaiting_answer" then
        notifications.info(failure or "The plan is waiting for your answer", "Harness task")
      elseif failure then
        diagnostic.set(state, "execution_notice", failure, { owner = operation_id,
          category = code or "command", severity = "error" })
        notifications.error(failure, "Harness task")
      end
    end
    -- A task change that committed before its dispatch failed consumed the submission; the host
    -- reports the failure, and offering the text again would invite a second, duplicate change.
    if failure and restore_draft and code ~= "task_change_committed_dispatch_failed" then restore_draft() end
    -- A resume that finds the plan waiting on its acceptance questions opens them.
    if code == "task_awaiting_answer" and session.harness == state then
      session_sync.reopen_question(false)
    end
    if completed then completed(not failure, failure) end
    winbar.render(state)
    if permission then winbar.refresh(state) end
  end)
  if permission then winbar.refresh() end
end

function M.toggle_write()
  M.apply({ action = "permission", change = { kind = "toggle_write_enabled" } })
end

return M
