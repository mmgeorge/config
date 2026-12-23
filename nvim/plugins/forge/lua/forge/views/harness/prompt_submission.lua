local activity = require("forge.views.harness.activity")
local attachment = require("forge.shared.prompt.attachment")
local composer_draft = require("forge.views.harness.composer")
local notifications = require("forge.infra.notifications")
local recap = require("forge.views.harness.recap")
local winbar = require("forge.views.harness.winbar")

local input_state = require("forge.views.harness.input_state")

local M = {}

---Submit the captured composer draft once the view can transfer its ownership.
---@param state ForgeHarnessPresentationState
---@param draft ForgePromptDraft
---@param delivery_text? string
---@param completed? fun(failure?: string)
function M.submit_composer(state, draft, delivery_text, completed)
  local context, failure
  if state.presentation then context, failure = state.presentation.capture_prompt()
  else failure = "Harness composer is not ready" end
  if not context then
    assert(failure)
    if completed then completed(failure) else notifications.error(failure, "ForgeHarness") end
    return
  end
  require("forge.text").invalidate(context.buffer)
  recap.clear(state)
  composer_draft.dismiss_completion(state.composer_buf)
  local restore
  if (draft.text:find("%S") or #draft.attachments > 0)
    and vim.api.nvim_buf_is_valid(context.buffer) and context.is_current() then
    restore = composer_draft.take(context.buffer, vim.split(draft.text, "\n", { plain = true }),
      draft.attachments, function() return context.is_current() and not state.queue_edit end, draft.placement)
  end
  M.submit(state, draft, function(send_failure)
    if completed then completed(send_failure) end
    winbar.refresh(state)
  end, restore, delivery_text)
end

---Submit a draft to a session and restore it if the host rejects delivery.
---@param state ForgeHarnessPresentationState
---@param draft ForgePromptDraft
---@param completed fun(failure?: string)
---@param restore? fun(check_only?: boolean): boolean
---@param delivery_text? string
function M.submit(state, draft, completed, restore, delivery_text)
  if not draft.text:find("%S") and #draft.attachments == 0 then
    completed("Prompt requires text or an attachment")
    return
  end
  local submitted_text = delivery_text or M.without_leading_blank_lines(draft.text)
  local authored = state.prompt_recall and draft.text ~= submitted_text
    and { text = draft.text, attachments = draft.attachments } or nil
  input_state.submit(state, {
    text = submitted_text, attachments = draft.attachments, placement = attachment.placement_for_text(draft, submitted_text),
  }, "auto", nil, completed, restore, authored)
end

---@class ForgePromptContext
---@field document string
---@field buffer integer
---@field is_current fun(): boolean

---Remove the empty lines that open a prompt, which the transcript would draw as a prompt marker
---alone above the text. Preserve trailing lines and indentation.
---@param text string
---@return string text
function M.without_leading_blank_lines(text)
  local blank_prefix = text:match("^%s*\n")
  return blank_prefix and text:sub(#blank_prefix + 1) or text
end

---Explain why no session is attached: a recorded startup failure, or startup still running.
---@param state table
---@param title string
function M.report_uninitialized(state, title)
  if state.start_failure then
    notifications.error("Harness failed to start: " .. state.start_failure .. ". Reopen Harness to retry.", title)
  else
    notifications.warn("Harness is still initializing", title)
  end
end

---Preserve drafts when the owner cannot execute them, while leaving navigation available.
---@param state ForgeHarnessPresentationState
---@return boolean
function M.admit_execution(state)
  local unavailable = state.startup_failure or activity.unavailable_reason(state)
  if not unavailable then return true end
  notifications.error("Session unavailable: " .. unavailable, "ForgeHarness")
  return false
end

function M.leave_composer_insert(state)
  if vim.api.nvim_get_current_win() == state.composer_win then vim.cmd.stopinsert() end
end


return M
