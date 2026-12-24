local activity = require("forge.views.harness.activity")
local client = require("forge.client")
local composer_draft = require("forge.views.harness.composer")
local task_commands = require("forge.views.harness.task_commands")
local layout = require("forge.views.harness.layout")
local notifications = require("forge.infra.notifications")
local picker_host = require("forge.views.harness.picker_host")
local rpc = require("forge.rpc")
local session = require("forge.session")
local session_actions = require("forge.views.harness.session_actions")
local session_fork = require("forge.views.harness.session_fork")
local session_sync = require("forge.views.harness.session_sync")
local winbar = require("forge.views.harness.winbar")

local M = {}

---@class ForgeRollbackInteraction
---@field id string
---@field ordinal integer
---@field prompt string
---@field opening? ForgeExchangeOpening
---@field state "queued"|"running"|"complete"|"failed"|"cancelled"|"interrupted"
---@field checkpoint_before? string
---@field elapsed_ms? integer
---@field edits? { file_count: integer, additions: integer, deletions: integer }
---@field rollback_unavailable? string Why the host cannot roll back starting with this interaction.
---@field task_command? string The `/goal` or `/plan` command a rollback of this task start returns.

---Put `text` in the composer and focus it for an immediate follow-up.
---
---`composer_free`, from `composer_draft.observe`, marks a restoration that completes long after the
---user acted, such as a rollback: it then writes only into a composer that holds no newer work,
---and moves the cursor only when the composer is already the current window, so a user who moved
---on keeps both their text and their window.
---@param text string
---@param composer_free? fun(): boolean
---@return boolean restored
function M.restore_composer_prompt(text, composer_free, target_state)
  local state = target_state or session.harness
  if composer_free then
    if not composer_free() then return false end
    composer_draft.set_text(state.composer_buf, text)
    if state.composer_win and vim.api.nvim_win_is_valid(state.composer_win) then
      layout.resize_composer(state.composer_buf, state.composer_win)
      if vim.api.nvim_get_current_win() == state.composer_win then
        local line_list = vim.api.nvim_buf_get_lines(state.composer_buf, 0, -1, false)
        vim.api.nvim_win_set_cursor(state.composer_win, { math.max(1, #line_list), #(line_list[#line_list] or "") })
      end
    end
    return true
  end
  composer_draft.set_text(state.composer_buf, text)
  layout.resize_composer(state.composer_buf, state.composer_win)
  vim.schedule(function()
    if not (state.composer_buf and vim.api.nvim_buf_is_valid(state.composer_buf)
      and state.composer_win and vim.api.nvim_win_is_valid(state.composer_win))
    then
      return
    end
    local line_list = vim.api.nvim_buf_get_lines(state.composer_buf, 0, -1, false)
    local last_line = line_list[#line_list] or ""
    vim.api.nvim_set_current_win(state.composer_win)
    vim.api.nvim_win_set_cursor(state.composer_win, { math.max(1, #line_list), #last_line })
    vim.cmd("startinsert!")
  end)
  return true
end

---Report a rollback failure and keep it in `:messages`.
---
---The notice fades, and a rollback the user confirmed must still explain afterwards why nothing
---changed, so the failure also enters message history.
---@param message string
---@param title? string
local function report_undo_failure(message, title)
  notifications.error(message, title or "Harness undo")
  pcall(vim.api.nvim_echo, { { (title or "Harness undo") .. ": " .. tostring(message), "ErrorMsg" } }, true, {})
end

---Confirm a files restore from its preview.
---
---Preparing the preview collects a running turn, because the preview compares the workspace with
---the closing checkpoint that only a settled exchange writes, so `stopped_turn` marks a preview
---prepared over a running turn and its Cancel says the turn already stopped.
---@param preview table
---@param interaction? ForgeRollbackInteraction
---@param stopped_turn? boolean
---@param selection? { exchange_id: string, latest_exchange_id: string }
local function confirm_restore_preview(preview, interaction, stopped_turn, selection)
  local state = session.harness
  local session_id, generation = state.session.id, client.host_get_generation()
  local function current()
    return session.harness == state and state.session and state.session.id == session_id
      and client.host_get_generation() == generation
  end
  local file_count = tonumber(preview.files) or 0
  local description = { ("%d %s will be restored."):format(file_count, file_count == 1 and "file" or "files"),
    "Git’s index will not change." }
  for _, warning in ipairs(preview.warnings or {}) do description[#description + 1] = warning end
  local choices = {
    { label = "Cancel", value = "cancel", detail = stopped_turn
      and "Keep files and history; the running turn was already stopped to compute this preview" or nil },
    { label = (preview.warning_count or 0) > 0 and "Restore anyway" or "Restore", value = "restore" },
  }
  if preview.next_offset then
    choices[#choices + 1] = { label = "More warnings", value = "more" }
  end
  picker_host.choose(state, "Restore checkpoint", table.concat(description, "\n"), choices, function(choice)
    if not current() or choice == "cancel" or not choice then return end
    if choice == "more" then
      rpc.active.exchange_rollback_preview(session_id, { preview_id = preview.preview_id, offset = preview.next_offset }, function(page, err)
        if not current() then return end
        if err then report_undo_failure(err) return end
        confirm_restore_preview(page, interaction, stopped_turn, selection)
      end)
      return
    end
    if state.restore_applying then return end
    -- A preview without an interaction undoes the last file restore and changes no conversation.
    local operation = { scope = interaction and "workspace" or "files" }
    state.restore_applying = operation
    winbar.render_status_hint(state)
    local composer_free = state.composer_buf and vim.api.nvim_buf_is_valid(state.composer_buf)
      and composer_draft.observe(state.composer_buf) or function() return false end
    rpc.active.exchange_rollback_apply(session_id, { preview_id = preview.preview_id }, function(_, err)
      if state.restore_applying ~= operation then return end
      state.restore_applying = nil
      winbar.render_status_hint(state)
      if not (state.session and state.session.id == session_id and client.host_get_generation() == generation) then return end
      session_sync.synchronize_state(nil, state)
      if not err then
        if interaction then M.restore_rolled_back_prompt(interaction, composer_free, state) end
        return
      end
      if session.harness ~= state then return end
      report_undo_failure(err)
      if err:find("preview is stale", 1, true) and selection then
        rpc.active.exchange_rollback_prepare(session_id, selection, function(refreshed, failure)
          if not current() then return end
          if failure then report_undo_failure(failure) return end
          confirm_restore_preview(refreshed, interaction, stopped_turn, selection)
        end)
      end
    end)
  end)
end

---Name the composer text that recreates a rolled-back exchange, or nil when the user wrote none.
---
---A goal or plan start returns as the command that started it, `/goal <objective>` or
---`/plan <request>`, which the host names as `task_command` because only it holds a plan's
---request. Other task starts and continuations carry Harness-authored instructions, which the
---user never typed and the next task transition regenerates.
---@param interaction ForgeRollbackInteraction
---@return string?
function M.rolled_back_prompt(interaction)
  if type(interaction.task_command) == "string" and interaction.task_command ~= "" then
    return interaction.task_command
  end
  if require("forge.render.harness.exchange_opening").notice(interaction.opening) then return nil end
  return interaction.prompt or ""
end

---Return a rolled-back exchange's input to the composer when the user wrote it.
---
---A native rewind can take seconds, so `composer_free` (from `composer_draft.observe` when the user
---confirmed the rollback) keeps the prompt out of a composer that now holds newer work.
---@param interaction ForgeRollbackInteraction
---@param composer_free? fun(): boolean
function M.restore_rolled_back_prompt(interaction, composer_free, state)
  local prompt = M.rolled_back_prompt(interaction)
  if not prompt then return end
  if not M.restore_composer_prompt(prompt, composer_free, state) and composer_free
    and prompt ~= "" then
    notifications.warn("The rolled-back prompt was not restored because the composer holds newer text",
      "Harness undo")
  end
end

---@param first_removed ForgeRollbackInteraction
---@param latest_exchange_id string
---@param retained_ordinal? integer
local function confirm_rollback(first_removed, latest_exchange_id, retained_ordinal)
  local state = session.harness
  local session_id, generation = state.session.id, client.host_get_generation()
  if state.restore_applying then return end
  -- Both scopes collect active execution before they change anything, and leave the task paused.
  -- Conversation only collects on confirmation; a files rollback collects to compute its preview.
  local busy = activity.busy(state)
  local choices = {
    { label = "Cancel", value = "cancel" },
    { label = "Conversation only", detail = (busy and "Stops the running turn. " or "") .. "Keep all current files",
      value = "conversation" },
  }
  if first_removed.checkpoint_before and not state.no_checkpoint then
    choices[#choices + 1] = { label = "Conversation and files",
      detail = (busy and "Stops the running turn to preview the files. " or "")
        .. ("Restore files from before Exchange %s"):format(first_removed.ordinal),
      value = "workspace" }
  end
  local title = retained_ordinal and ("Roll back after Exchange %s"):format(retained_ordinal)
    or "Roll back to the start"
  local selection = { exchange_id = first_removed.id, latest_exchange_id = latest_exchange_id }
  picker_host.choose(state, title, "Choose what to roll back", choices, function(choice)
    if session.harness ~= state or not state.session or state.session.id ~= session_id
      or client.host_get_generation() ~= generation then return end
    if not choice or choice == "cancel" or state.restore_applying then return end
    if choice == "workspace" then
      rpc.active.exchange_rollback_prepare(session_id, selection, function(preview, err)
        if session.harness ~= state or not state.session or state.session.id ~= session_id
          or client.host_get_generation() ~= generation then return end
        if err then report_undo_failure(err) return end
        confirm_restore_preview(preview, first_removed, busy, selection)
      end)
      return
    end
    if choice ~= "conversation" then return end
    local operation = { scope = "conversation" }
    state.restore_applying = operation
    winbar.render_status_hint(state)
    local composer_free = state.composer_buf and vim.api.nvim_buf_is_valid(state.composer_buf)
      and composer_draft.observe(state.composer_buf) or function() return false end
    local rollback = vim.tbl_extend("force", selection, { scope = "conversation" })
    task_commands.apply({ action = "undo", rollback = rollback }, nil, function(applied, failure)
      if state.restore_applying ~= operation then return end
      state.restore_applying = nil
      winbar.render_status_hint(state)
      -- The task command already showed the failure as a notice; message history keeps it.
      if not applied and failure then
        pcall(vim.api.nvim_echo, { { "Harness undo: " .. tostring(failure), "ErrorMsg" } }, true, {})
      end
      if not applied or not state.session or state.session.id ~= session_id
        or client.host_get_generation() ~= generation then return end
      M.restore_rolled_back_prompt(first_removed, composer_free, state)
    end)
  end)
end

local function open_exchange_picker(state, title, option_list, selected_index, empty_text, choose)
  picker_host.choose(state, title, nil, option_list, choose, {
    empty_text = empty_text,
    selected_index = selected_index,
    wrap_selection = false,
    assign_choice_keys = false,
    height_ratio = 0.3,
    column_headers = { "Time", "Checkpoint", "Details" },
    flexible_column = 3,
    preview = state.transcript_view and state.transcript_view.exchange_preview
      and state.transcript_view.exchange_preview(state.transcript_win),
  })
end

---Open a picker that forks at the exact selected provider turn.
---@param restore_draft? fun(): boolean
function M.open_fork_at_picker(restore_draft)
  local state = session.harness
  local session_id = state.session and state.session.id
  if not session_id then
    if restore_draft then restore_draft() end
    return
  end
  if not (state.capability and state.capability.native_fork == true) then
    if restore_draft then restore_draft() end
    notifications.warn("The current provider does not support session fork", "ForgeHarness")
    return
  end
  session_fork.pick_exchange({
    id = session_id,
    host = function() return picker_host.for_session(state) end,
    current = function()
      return session.harness == state and state.session ~= nil and state.session.id == session_id
    end,
    preview = function()
      return state.transcript_view and state.transcript_view.exchange_preview
        and state.transcript_view.exchange_preview(state.transcript_win)
    end,
    refused = restore_draft,
    choose = function(destination)
      session_actions.fork_session(nil, { exchange_id = destination.id, turn_id = destination.turn_id, restore_draft = restore_draft })
    end,
  })
end

---Open interaction history before choosing a rollback scope.
---
---Each exchange row names the last exchange to keep. The host takes the first exchange to remove,
---which also supplies the file checkpoint and the prompt to return to the composer.
---@param recovery? table interrupted restore status from `session.active.exchange.recovery`
---@param refused fun() puts the `/undo` command back when no list opens
local function open_exchange_undo_picker(recovery, refused)
  local state = session.harness
  -- Every rollback rewinds the provider conversation natively; Harness never replays history.
  if not (state.capability and state.capability.native_conversation_rewind == true) then
    notifications.warn("Conversation rollback is unsupported: the current provider cannot rewind its conversation", "Harness undo")
    refused()
    return
  end
  local session_id, generation = state.session and state.session.id, client.host_get_generation()
  if not session_id then refused() return end
  rpc.session.exchange_list(session_id, {}, function(interaction_list, request_error)
    if session.harness ~= state or not state.session or state.session.id ~= session_id
      or client.host_get_generation() ~= generation then return end
    if request_error then
      report_undo_failure(request_error)
      refused()
      return
    end
    local exchange_picker = require("forge.views.harness.exchange_picker")
    local current_exchange_list = exchange_picker.current(interaction_list)
    local option_list = {}
    if recovery and not recovery.pending then
      option_list[#option_list + 1] = { id = "undo-file-restore", label = "Undo last file restore",
        columns = { "", "", "Undo last file restore" }, value = { undo_file_restore = true } }
    end
    local first_exchange = current_exchange_list[1]
    if first_exchange then
      local unavailable = first_exchange.rollback_unavailable
      option_list[#option_list + 1] = {
        id = "before-first-exchange",
        label = "Before first exchange" .. (unavailable and " · unavailable" or ""),
        columns = { "", "", unavailable and ("Before first exchange · " .. unavailable) or "Before first exchange" },
        value = { first_removed = first_exchange },
      }
    end
    exchange_picker.append(option_list, current_exchange_list, function(interaction, first_removed)
      return {
        suffix = not first_removed and " · latest" or nil,
        unavailable = first_removed and first_removed.rollback_unavailable,
        disabled_reason = not first_removed and "There are no later exchanges to roll back" or nil,
        value = { id = interaction.id, retained_ordinal = interaction.ordinal, first_removed = first_removed },
      }
    end)
    open_exchange_picker(
      state,
      "Undo",
      option_list,
      #option_list,
      "This session has no exchanges available to undo.",
      function(destination)
        if session.harness ~= state or not state.session or state.session.id ~= session_id
          or client.host_get_generation() ~= generation then return end
        if destination.undo_file_restore then
          rpc.active.exchange_recovery(session_id, { action = "undo" }, function(preview, err)
            if session.harness ~= state or not state.session or state.session.id ~= session_id
              or client.host_get_generation() ~= generation then return end
            if err then report_undo_failure(err, "Harness recovery") return end
            confirm_restore_preview(preview)
          end)
        elseif destination.first_removed then
          local removed = destination.first_removed
          if removed.rollback_unavailable then
            report_undo_failure(removed.rollback_unavailable)
          else
            local latest = interaction_list[#interaction_list]
            confirm_rollback(removed, latest.id, destination.retained_ordinal)
          end
        end
      end
    )
  end)
end

---Open interaction history directly unless an unfinished file restore needs recovery.
---
---`refused`, from `composer_draft.take` when `/undo` was submitted, returns the command to the
---composer when no picker opens, so a refusal never consumes what the user typed.
---@param refused? fun()
function M.open_undo_picker(refused)
  refused = refused or function() end
  local state = session.harness
  if state.restore_applying then
    notifications.warn("A rollback is already in progress", "Harness undo")
    refused()
    return
  end
  if not state.session then refused() return end
  local session_id, generation = state.session.id, client.host_get_generation()
  rpc.active.exchange_recovery(session_id, {}, function(recovery, err)
    if session.harness ~= state or not state.session or state.session.id ~= session_id
      or client.host_get_generation() ~= generation then return end
    if err then report_undo_failure(err, "Harness recovery") refused() return end
    if not recovery or recovery == vim.NIL then open_exchange_undo_picker(nil, refused) return end
    if recovery.applying then
      notifications.warn("A rollback is already in progress", "Harness undo")
      refused()
      return
    end
    if not recovery.pending then open_exchange_undo_picker(recovery, refused) return end
    local choices = { { label = "Cancel", value = "cancel" } }
    choices[#choices + 1] = { label = "Continue interrupted restore", value = "continue" }
    choices[#choices + 1] = { label = "Restore pre-restore files", value = "undo" }
    picker_host.choose(state, "Harness restore", "An interrupted restore requires recovery.", choices, function(choice)
      if session.harness ~= state or not state.session or state.session.id ~= session_id
        or client.host_get_generation() ~= generation then return end
      if choice ~= "undo" and choice ~= "continue" then return end
      rpc.active.exchange_recovery(session_id, { action = choice }, function(result, failure)
        if session.harness ~= state or not state.session or state.session.id ~= session_id
          or client.host_get_generation() ~= generation then return end
        if failure then
          report_undo_failure(failure, "Harness recovery")
        elseif choice == "undo" then
          confirm_restore_preview(result)
          return
        end
        session_sync.synchronize_state(nil, state)
      end)
    end)
  end)
end

return M
