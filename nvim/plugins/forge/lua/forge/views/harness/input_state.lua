local M = {}
local client = require("forge.client")
local rpc = require("forge.rpc")
local notifications = require("forge.infra.notifications")
local command = require("forge.command")

---@class ForgeInputViewState
---@field session_id string
---@field runtime_epoch? string
---@field host_generation integer
---@field revision integer
---@field confirmed table[] Committed host input; never optimistically edited.
---@field drafts table[] Unacknowledged or rejected editor drafts, ineligible for sending.
---@field entry_by_id table<string, table> Stable display objects for queue editing.
---@field saving table<string, integer> Pending edit requests per message ID.
---@field removing table<string, integer> In-flight editor commands that remove a message, which no
---  list draws while the host has yet to answer.
---@field edit_waiters table<string, fun()[]> Reservations waiting for an edit request's result.
---@field saved_edit table<string, ForgeSavedQueueEdit> Queue edits the user saved that the host has
---  yet to publish, drawn in place of the host's text so a saved row never shows its old text.
---@field refreshing? boolean
---@field required_revision? integer
---@field suspended boolean
---@field control_revision integer
---@field pause_operation_id? string
---@field submission_fence? ForgeInputControlFence Queue control that submissions made by the action
---  `under_fence` runs follow, captured when the user pressed the action's key.
---@field changed fun()

---@class ForgeInputControlFence
---@field input table Input state when the fence was captured.
---@field control_revision integer Queue control revision the user had seen.
---@field pause_operation_id? string Newest interrupt the user had requested.

---@class ForgeSavedQueueEdit
---@field text string Draft the user saved, as the composer showed it.
---@field revision? integer Original message revision. The host publishes the edit at a
---  later revision. Unset while the edit waits for its reservations.
---@field draft? ForgePromptDraft Submitted text, paths, and live attachment positions.

local function index_of(entries, id)
  for index, entry in ipairs(entries) do if entry.id == id then return index end end
end

local function owns_input(state, input)
  return state.input == input and not state.switching_provider and not state.host_error
    and state.session and state.session.id == input.session_id and state.runtime_epoch == input.runtime_epoch
    and client.host_get_generation() == input.host_generation
end

---Check whether the session's input state still belongs to the current host.
---@param state ForgeHarnessViewState
---@return boolean
function M.is_current(state)
  return state.input ~= nil and owns_input(state, state.input) == true
end

-- Preserve display identity for editor-owned drafts without mutating the host's input state.
local function display_entry(input, entry, saved)
  local target = input.entry_by_id[entry.id] or {}
  input.entry_by_id[entry.id] = target
  local placement = entry.placement
  for _, candidate in ipairs({ target, saved and saved.draft }) do
    if candidate.placement and entry.text == candidate.text
      and vim.deep_equal(entry.attachments or {}, candidate.attachments or {}) then
      placement = candidate.placement
    end
  end
  for key in pairs(target) do target[key] = nil end
  for key, value in pairs(entry) do target[key] = value end
  target.placement = placement
  return target
end

-- Purposes of input the host produces for a task itself, never submitted by any view.
local host_produced_purpose = {
  task_entry = true, task_continuation = true, check_result = true,
}

---@param entry table
---@return boolean
local function host_produced(entry)
  local purpose = entry.purpose
  return type(purpose) == "table" and host_produced_purpose[purpose.kind] == true
end

-- Keep editor action targets and drafts separate from the host's status document.
local function render(state)
  local input = state.input
  local queue, steering, handoff, submitting, retained, known = {}, {}, {}, {}, {}, {}
  local function place(entry, destination)
    local saved = input.saved_edit[entry.id]
    local saved_locally
    if saved and saved.revision and (entry.revision or 0) > saved.revision then
      saved_locally, input.saved_edit[entry.id] = saved, nil
      saved = nil
    end
    if destination then
      local displayed = display_entry(input, entry, saved_locally)
      displayed.saved_text = saved and saved.text
      destination[#destination + 1] = displayed
    end
    retained[entry.id] = true
  end
  for _, entry in ipairs(input.confirmed) do
    known[entry.id] = true
    local destination
    if not (host_produced(entry) or input.removing[entry.id] or entry["delivery"] == "accepted") then
      if entry["delivery"] == "delivering" then
        if entry.route == "steering" then destination = steering
        elseif not entry.can_steer then destination = handoff
        else destination = submitting end
      else
        destination = queue
      end
    end
    place(entry, destination)
  end
  for _, draft in ipairs(input.drafts) do
    if not known[draft.id] then place(draft, draft.draft_state == "pending" and submitting or queue) end
  end
  for id, entry in pairs(input.entry_by_id) do
    if not retained[id] and not (state.queue_edit and state.queue_edit.drafts[entry]) then
      input.entry_by_id[id] = nil
    end
  end
  for id in pairs(input.saved_edit) do if not retained[id] then input.saved_edit[id] = nil end end
  state.queue, state.pending_steer, state.pending_handoff, state.pending_submit = queue, steering, handoff, submitting
  input.changed()
end


local function discard_draft(input, id)
  local index = index_of(input.drafts, id)
  if index then table.remove(input.drafts, index) end
end

---Apply ordered host input observations; only a missing baseline requires a snapshot.
---@param state table
---@param input ForgeInputViewState
---@param update table
local function apply_confirmed_update(state, input, update)
  if update.revision < input.revision then return end
  if type(update.snapshot) == "table" and update.snapshot.revision >= (input.required_revision or input.revision) then
    input.confirmed = vim.deepcopy(update.snapshot.messages)
    input.revision = update.snapshot.revision
    if (update.snapshot.control_revision or 0) >= input.control_revision then
      input.suspended = update.snapshot.suspended
      input.control_revision = update.snapshot.control_revision or input.control_revision
    end
    input.required_revision = nil
    for _, entry in ipairs(input.confirmed) do discard_draft(input, entry.id) end
  elseif update.revision > input.revision then
    if input.required_revision or update.revision ~= input.revision + 1 then
      input.required_revision = math.max(input.required_revision or 0, update.revision)
      M.refresh(state)
      return
    end
    for _, id in ipairs(update.removed or {}) do
      local index = index_of(input.confirmed, id)
      if index then table.remove(input.confirmed, index) end
      local draft = input.drafts[index_of(input.drafts, id) or 0]
      if not (draft and draft.pickup_unconfirmed) then discard_draft(input, id) end
    end
    for _, message in ipairs(update.upsert or {}) do
      local index = index_of(input.confirmed, message.id)
      if index then input.confirmed[index] = vim.deepcopy(message)
      elseif update.prepend then table.insert(input.confirmed, 1, vim.deepcopy(message))
      else input.confirmed[#input.confirmed + 1] = vim.deepcopy(message) end
      discard_draft(input, message.id)
    end
    input.revision = update.revision
    if (update.control_revision or 0) >= input.control_revision then
      input.suspended = update.suspended
      input.control_revision = update.control_revision or input.control_revision
    end
  end
  render(state)
end

---Receive one host input observation.
---A Stop result hands drafts to the composer. The host retains recovery copies until the
---composer applies that result, so a disconnect leaves the drafts recoverable.
---@param state table
---@param update table
function M.receive(state, update)
  local input = state.input
  if not input or type(update.revision) ~= "number" then return end
  apply_confirmed_update(state, input, update)
end

---Remember live positions before Stop can replace the original entries with recovery copies.
function M.capture_stop_drafts(state, operation_id)
  local input = state.input
  if not input then return function() end end
  local original = vim.tbl_extend("force", {}, input.entry_by_id)
  return function(drafts, ids)
    if state.input ~= input then return end
    local prefix = ("stop-draft:%d:%s:"):format(#operation_id, operation_id)
    for index, draft in ipairs(drafts) do
      local id = ids[index] and ids[index].id
      if type(id) == "string" and vim.startswith(id, prefix) then
        local source_id = id:sub(#prefix + 1)
        local entry = input.entry_by_id[source_id] or original[source_id]
        if entry and entry.text == draft.text and vim.deep_equal(entry.attachments or {}, draft.attachments or {}) then
          draft.placement = entry.placement
        end
      end
    end
  end
end

---Release one removal mark; a message whose removal did not happen is drawn again.
---@param state table
---@param input ForgeInputViewState
---@param id string
function M.release_removal(state, input, id)
  local remaining = input.removing[id] - 1
  input.removing[id] = remaining > 0 and remaining or nil
  if not input.removing[id] and state.input == input then render(state) end
end

---@param state table
---@param changed fun()
---@param baseline? ForgeInputSnapshot
function M.attach(state, changed, baseline)
  if not state.session then return end
  local previous = state.input
  if previous and owns_input(state, previous) then
    state.input.changed = changed
    if baseline then M.receive(state, { revision = baseline.revision, snapshot = baseline })
    else M.refresh(state) end
    return
  end
  state.input = {
    session_id = state.session.id, runtime_epoch = state.runtime_epoch,
    host_generation = client.host_get_generation(), revision = 0, control_revision = 0,
    confirmed = {}, drafts = {}, entry_by_id = {}, suspended = false, changed = changed,
    saving = {}, removing = {}, edit_waiters = {}, saved_edit = {},
  }
  if previous and previous.session_id == state.session.id then
    for _, draft in ipairs(previous.drafts) do
      draft.draft_state = "unknown"
      draft.error = "The session owner changed. Confirm the original command before resending."
      state.input.drafts[#state.input.drafts + 1] = draft
    end
    if state.queue_edit then
      state.failed_queue_edit = state.queue_edit
      state.failed_queue_edit.failure = "The session owner changed. Unqueue this draft to retain it separately."
      state.queue_edit = nil
    end
  end
  if baseline then M.receive(state, { revision = baseline.revision, snapshot = baseline })
  else M.refresh(state) end
end

---Read a baseline for initial attachment, reconnect, or a gap in the input revisions.
---@param state table
function M.refresh(state)
  local input = state.input
  if not input or state.switching_provider or state.host_error then return end
  if input.runtime_epoch ~= state.runtime_epoch or input.host_generation ~= client.host_get_generation() then
    M.attach(state, input.changed)
    return
  end
  if input.refreshing then return end
  input.refreshing = true
  rpc.active.input_get(input.session_id, {}, function(result, failure)
    if state.input ~= input then return end
    input.refreshing = false
    if not owns_input(state, input) then return end
    if failure or not result then
      notifications.error(failure or "Input state is missing", "Harness messages")
      return
    end
    if result.revision < (input.required_revision or input.revision) then return end
    M.receive(state, { revision = result.revision, snapshot = result })
  end)
end

---Submit one immutable command; shared command transport owns all observation and recovery.
---@param state table
---@param action table
---@param callback? fun(failure: string?, detail: table?)
---@param target? table
---@param restore? fun(check_only?: boolean): boolean Returns a rejected submission's text to the composer when it is free.
---@param placement? ForgeAttachmentPlacement[]
function M.perform(state, action, callback, target, restore, placement)
  local input = state.input
  local id = command.identity()
  local draft
  local history_settled
  if action.kind == "submit" then
    draft = vim.deepcopy(action.message)
    draft.placement = placement
  elseif action.kind == "compact" then
    draft = { id = action.id, text = "/compact", can_steer = false, purpose = { kind = "compact" } }
  end
  if draft then
    history_settled = require("forge.views.harness.prompt_history").track_admission(state)
    draft.local_only, draft.draft_state = true, "pending"
    draft.submission_target = target and vim.deepcopy(target)
    input.drafts[#input.drafts + 1] = draft
    render(state)
  end
  local completed = false
  local edits_sent = {}
  local removing = {}
  for _, edit in ipairs(action.kind == "commit" and action.edits or {}) do
    edits_sent[#edits_sent + 1] = edit.id
    input.saving[edit.id] = (input.saving[edit.id] or 0) + 1
    if edit.text == "" and not edit.config and #(edit.attachments or {}) == 0 then removing[#removing + 1] = edit.id end
  end
  if action.kind == "remove" then removing[#removing + 1] = action.id end
  for _, removed_id in ipairs(removing) do input.removing[removed_id] = (input.removing[removed_id] or 0) + 1 end
  if #removing > 0 then render(state) end
  -- A submission follows the queue control of the moment its key was pressed: the host resumes a
  -- paused queue only for a submission that follows the pause.
  local control = draft and input.submission_fence or input
  rpc.active.input_apply(input.session_id, command.input_request(control, action, target, id), function(result, failure, detail)
    if completed then return end
    completed = true
    local waiters = {}
    -- Release waiting edits only after updating the displayed revision, so waiters
    -- observe the revision the host published.
    local function finish_edits()
      for _, removed_id in ipairs(removing) do M.release_removal(state, input, removed_id) end
      for _, edit_id in ipairs(edits_sent) do
        local remaining = input.saving[edit_id] - 1
        input.saving[edit_id] = remaining > 0 and remaining or nil
        if not input.saving[edit_id] then
          for _, waiter in ipairs(input.edit_waiters[edit_id] or {}) do waiters[#waiters + 1] = waiter end
          input.edit_waiters[edit_id] = nil
        end
      end
      for _, waiter in ipairs(waiters) do waiter() end
    end
    -- A rejected submission returns to the composer while it is free, and otherwise stays as a
    -- failed row carrying the host's reason, so its text is never left only in a pending row.
    local function reject(owner, reason)
      local uncertain = detail and detail.code == "outcome_unknown"
      if not uncertain and restore and restore() then
        discard_draft(owner, draft.id)
        if state.input and state.input ~= owner then discard_draft(state.input, draft.id) end
        return
      end
      discard_draft(owner, draft.id)
      draft.draft_state = uncertain and "unknown" or "rejected"
      draft.error = reason
      owner.drafts[#owner.drafts + 1] = draft
    end
    if not owns_input(state, input) then
      -- The view moved to another session, epoch, or host while the command was in flight. The
      -- caller still owns state tied to this command, so it hears the settlement as a failure.
      -- The replacement input state already carries its own copy of the draft.
      if draft and failure and state.input == input then
        reject(input, failure)
        render(state)
      end
      if failure then notifications.error(failure, "Harness message") end
      if history_settled then history_settled() end
      if callback then callback(failure or "Harness input changed before the host answered", detail) end
      finish_edits()
      return
    end
    local admitted = draft and not index_of(input.drafts, draft.id)
    if result then
      M.receive(state, result)
      failure = result.error or failure
    end
    if admitted then failure = nil end
    if draft then
      if failure then reject(input, failure) else discard_draft(input, draft.id) end
      render(state)
    end
    if failure then notifications.error(failure, "Harness message") end
    if failure and action.kind == "reserve" then
      require("forge.infra.perf").diagnostic("ui.queue.rejected", { reason = "reservation_failed",
        entry_id = action.id, operation_id = id, session_id = input.session_id,
        code = result and result.error_code or (detail and detail.code) })
    end
    if history_settled then history_settled() end
    if callback then callback(failure, detail) end
    finish_edits()
  end)
end

---Run `continuation` when the host has answered every pending edit for this message.
---A reservation must name the revision that result publishes, so it cannot read the displayed
---revision while an edit request for the same message is still pending.
---@param state table
---@param id string
---@param continuation fun()
function M.after_pending_edits(state, id, continuation)
  local input = state.input
  if not input.saving[id] then continuation() return end
  local waiters = input.edit_waiters[id] or {}
  input.edit_waiters[id] = waiters
  waiters[#waiters + 1] = continuation
end

---Draw `text` as the queued message `id` from the frame the user saves its edit.
---
---The edit ends in the editor before the host acknowledges the edit, and the host's copy still holds
---the old text until then. Call again with the source `revision` after sending the edit; the
---row keeps `text` until the host publishes a later revision of the message.
---@param state table
---@param id string
---@param text string
---@param revision? integer
---@param draft? ForgePromptDraft
function M.hold_saved_edit(state, id, text, revision, draft)
  state.input.saved_edit[id] = { text = text, revision = revision, draft = draft }
  render(state)
end

---Stop drawing a saved edit the host did not take, so the row shows the message the host holds.
---@param state table
---@param id string
function M.release_saved_edit(state, id)
  if not (state.input and state.input.saved_edit[id]) then return end
  state.input.saved_edit[id] = nil
  render(state)
end

---Discard an editor-only recovery draft without sending a host input mutation.
function M.discard_rejected(state, id)
  discard_draft(state.input, id)
  render(state)
end

---Remove the user follow-ups visible in the queue when the command starts.
---@param state table
function M.clear_queue(state)
  local input = state.input
  if not input then return end
  local removals, discarded = {}, false
  for _, entry in ipairs(state.queue or {}) do
    if not host_produced(entry) then
      if not entry.local_only then
        removals[#removals + 1] = { kind = "remove", id = entry.id, revision = entry.revision }
      elseif entry.draft_state ~= "pending" then
        discard_draft(input, entry.id)
        discarded = true
      end
    end
  end
  if discarded and #removals == 0 then render(state) end
  for _, action in ipairs(removals) do M.perform(state, action) end
end

---Retry explicitly rejected content, keeping drafts with an unknown outcome blocked for inspection.
---
---A message the host holds is retried by the host, which also resumes a paused queue. A draft only
---the editor holds, such as a prompt a Stop returned while the composer was busy, has no host entry
---to retry, so it is submitted again. That submission keeps `can_steer`, and a follow-up does
---not resume the queue the Stop paused: the retried draft then sat in the paused queue until a
---second key press resumed it. A retry asks to send the message now, so once the host has queued
---the draft this resumes a queue that is still paused, as the host does for its own retry.
function M.retry(state, entry)
  if not entry.local_only then
    M.perform(state, { kind = "retry", id = entry.id, revision = entry.revision })
    return
  end
  if entry.draft_state == "unknown" then
    notifications.error(entry.error, "Harness message recovery")
    return
  end
  local compact = entry.purpose and entry.purpose.kind == "compact"
  if not compact and require("forge.shared.prompt.slash_command").parse(entry.text).name then
    notifications.warn("Edit this queued draft before sending it as a prompt.", "Harness messages")
    return
  end
  M.discard_rejected(state, entry.id)
  local input = state.input
  local function resume_after_retry(failure)
    if not failure and state.input == input and input.suspended then M.resume(state) end
  end
  if compact then
    M.perform(state, { kind = "compact", id = entry.id }, resume_after_retry)
    return
  end
  local message = { id = entry.id, text = entry.text, attachments = entry.attachments or {},
    purpose = entry.purpose, config = entry.config, can_steer = entry.can_steer,
    authored = entry.authored }
  M.perform(state, { kind = "submit", message = message }, resume_after_retry, entry.submission_target, nil, entry.placement)
end

---Resume sending a queue that an interrupt paused, keeping its order.
function M.resume(state)
  M.perform(state, { kind = "resume" })
end

---Capture the queue control the user sees, for a submission whose key runs its action later.
---
---A composer send waits one main-loop turn for a paste still arriving, while an interrupt runs at
---once, so `Ctrl-S Ctrl-C` reaches the host as the cancel followed by the submission. Stamped at
---send time, that submission claimed to follow the interrupt, and the host resumed the paused
---queue with it and ran it once the stop settled.
---@param state table
---@return ForgeInputControlFence?
function M.control_fence(state)
  local input = state.input
  if not input then return nil end
  return { input = input, control_revision = input.control_revision, pause_operation_id = input.pause_operation_id }
end

---Run `action` so that the submissions it makes follow `fence` rather than the current control.
---
---A fence from another input state, such as one replaced by a session switch, is ignored.
---@param state table
---@param fence? ForgeInputControlFence
---@param action fun()
function M.under_fence(state, fence, action)
  local input = state.input
  if not (fence and input and fence.input == input) then return action() end
  local previous = input.submission_fence
  input.submission_fence = fence
  local ok, failure = pcall(action)
  input.submission_fence = previous
  if not ok then error(failure, 0) end
end

local function send(state, draft, can_steer, config, callback, restore, authored, target)
  local message = { id = command.identity(), text = draft.text, attachments = draft.attachments,
    purpose = { kind = "user" }, config = config, can_steer = can_steer, authored = authored }
  M.perform(state, { kind = "submit", message = message }, callback, target, restore, draft.placement)
  return message.id
end

---Send a prompt that can steer the running turn. Retain its draft until the host acknowledges it.
---
---`restore` puts the text back into the composer when the host rejects the submission and the
---composer is still free.
---@param restore? fun(check_only?: boolean): boolean
---@param authored? ForgePromptDraft Exact composer draft when the sent text differs.
---@param draft ForgePromptDraft
function M.submit(state, draft, config, callback, restore, authored, target)
  return send(state, draft, true, config, callback, restore, authored, target)
end

---Queue a prompt for its own exchange. Retain its draft until the host acknowledges it.
---@param restore? fun(check_only?: boolean): boolean
---@param authored? ForgePromptDraft Exact composer draft when the sent text differs.
---@param draft ForgePromptDraft
function M.queue(state, draft, config, callback, restore, authored)
  return send(state, draft, false, config, callback, restore, authored)
end

---Queue context compaction at the current input control fence.
---@param state ForgeHarnessViewState
---@param restore fun(check_only?: boolean): boolean
function M.queue_compaction(state, restore)
  M.perform(state, { kind = "compact", id = command.identity() }, nil, nil, restore)
end

---@return string
function M.reservation()
  return command.identity()
end

return M
