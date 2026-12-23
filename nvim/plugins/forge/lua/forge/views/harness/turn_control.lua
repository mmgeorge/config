local activity = require("forge.views.harness.activity")
local input_state = require("forge.views.harness.input_state")
local notifications = require("forge.infra.notifications")
local rpc = require("forge.rpc")
local session = require("forge.session")
local winbar = require("forge.views.harness.winbar")

local M = {}

---Cancel the root exchange independently of the selected child timeline.
---@param state table
---@param reserved? ForgeReservedStop Identity a key handler reserved for this stop before it could run.
function M.cancel_exchange(state, reserved)
  local session_id = state.session and state.session.id
  if reserved and reserved.input ~= state.input then
    M.withdraw_reserved_stop(reserved)
    reserved = nil
  end
  if not session_id or state.stop_request_id then
    if reserved then M.withdraw_reserved_stop(reserved) end
    return
  end
  local epoch = state.runtime_epoch
  local operation_id = reserved and reserved.operation_id or require("forge.command").identity()
  local restore_positions = input_state.capture_stop_drafts(state, operation_id)
  local previous_control
  if reserved then previous_control = reserved.previous
  else previous_control = state.input and state.input.pause_operation_id end
  local foreground_id = state.activity and state.activity.foreground_id
  local check_run_id
  local terminals_visible
  if #(state.pending_submit or {}) == 0 and #(state.pending_handoff or {}) == 0 then
    if state.checks_running and (not foreground_id or not activity.turn_running(state)) then
      check_run_id = state.active_check_run
    elseif state.activity then
      local view = state.presentation and state.presentation.status_view
      local inventory = view and view.context and view.context.background_terminals
      terminals_visible = inventory and inventory.supported and #(inventory.terminal or {}) > 0 or nil
      if not foreground_id and (terminals_visible or not activity.busy(state)) then foreground_id = vim.NIL end
    end
  end
  if state.input then state.input.pause_operation_id = operation_id end
  state.stop_request_id = operation_id
  rpc.active.turn_cancel(session_id, { operation_id = operation_id, restore_prompt_if_no_output = true,
      foreground_id = foreground_id, check_run_id = check_run_id, runtime_epoch = epoch,
      terminals_visible = terminals_visible,
      last_foreground_id = state.activity and state.activity.last_foreground_id }, function(result, failure)
    if not state.session or state.session.id ~= session_id or state.runtime_epoch ~= epoch
      or state.stop_request_id ~= operation_id then return end
    state.stop_request_id = nil
    local outcome = result and result.outcome
    if outcome and outcome.outcome == "cancelled" and outcome.result.disposition == "retracted" then
      require("forge.views.harness.session_name").forget_opening(state, outcome.result.exchange)
    end
    if result and type(result.restored_drafts) == "table" and type(result.restored_draft_ids) == "table" then
      restore_positions(result.restored_drafts, result.restored_draft_ids)
    end
    -- The reply holds the queue as the Stop committed it. Apply it before the Stop reads as
    -- settled, because the matching `input_changed` event can arrive after this reply.
    if state.input and result and type(result.input) == "table" and type(result.input.revision) == "number" then
      input_state.receive(state, { revision = result.input.revision, snapshot = result.input })
    end
    if state.input and state.input.pause_operation_id == operation_id then
      if result and type(result.input_control_revision) == "number"
        and result.input_control_revision >= state.input.control_revision then
        state.input.control_revision = result.input_control_revision
        if type(result.input_suspended) == "boolean" then state.input.suspended = result.input_suspended end
        state.input.pause_operation_id = type(result.input_control_operation_id) == "string"
          and result.input_control_operation_id or nil
      elseif failure then
        state.input.pause_operation_id = previous_control
      end
    end
    if result and type(result.restored_drafts) == "table"
      and require("forge.views.harness.composer").prepend_restored(state.composer_buf, result.restored_drafts)
      and state.input and type(result.restored_draft_ids) == "table" then
      -- The host keeps a recovery copy until the composer has the draft.
      for _, draft in ipairs(result.restored_draft_ids) do
        input_state.perform(state, { kind = "remove", id = draft.id, revision = draft.revision })
      end
    end
    if failure then notifications.error(failure, "Harness cancellation") end
    if session.harness == state then winbar.render() end
  end)
end

---@class ForgeReservedStop
---@field input table Input projection whose queue control names the stop.
---@field operation_id string Identity the stop request will carry.
---@field previous? string Queue control the projection named before the reservation.

---Name a stop at the moment its key is pressed, for a stop whose request runs a step later.
---
---A prompt submitted between the key and the request reads the queue control when its own key is
---pressed. Without the reservation it named the control from before the stop, and the host kept it
---in the queue that the stop paused.
---@return ForgeReservedStop?
function M.reserve_stop()
  local state = session.harness
  local input = state.input
  if not input or state.host_error or state.selected_agent_run_id
    or state.stop_request_id
    or not (state.session and state.session.id) then
    return nil
  end
  local reserved = { input = input, operation_id = require("forge.command").identity(),
    previous = input.pause_operation_id }
  input.pause_operation_id = reserved.operation_id
  return reserved
end

---Return the queue control to what it named before a reserved stop that never ran.
---@param reserved ForgeReservedStop
function M.withdraw_reserved_stop(reserved)
  if reserved.input.pause_operation_id == reserved.operation_id then
    reserved.input.pause_operation_id = reserved.previous
  end
end

---@param reserved? ForgeReservedStop
---@return nil
function M.cancel_turn(reserved)
  if type(reserved) ~= "table" or type(reserved.operation_id) ~= "string" then reserved = nil end
  local state = session.harness
  if state.host_error or state.selected_agent_run_id then
    if reserved then M.withdraw_reserved_stop(reserved) end
    if state.host_error then winbar.render(state) return end
    notifications.warn("Return to Main to stop the parent turn.", "Agents")
    return
  end
  M.cancel_exchange(state, reserved)
end

---Interrupt the visible root foreground.
function M.interrupt_turn()
  local state = session.harness
  if not state.session or state.selected_agent_run_id or state.host_error then return end
  rpc.active.turn_interrupt(state.session.id, {}, function(_, failure)
    if failure then notifications.error(failure, "Harness interrupt") end
  end)
end

return M
