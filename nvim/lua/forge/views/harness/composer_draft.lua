local M = {}
local attachment = require("forge.views.harness.attachment")

---Prepend restored input to the draft present when Stop replies.
---@param buffer integer?
---@param drafts ForgePromptDraft[]
---@return boolean applied
function M.prepend_restored(buffer, drafts)
  if not buffer or not vim.api.nvim_buf_is_valid(buffer) or #drafts == 0 then return false end
  local current = attachment.capture(buffer)
  local selection, placement, text = {}, {}, {}
  local offset = 0

  for _, draft in ipairs(drafts) do
    local points = draft.placement or attachment.positions(draft.text, draft.attachments or {})
    for index, path in ipairs(draft.attachments or {}) do
      local point = points and points[index]
      selection[#selection + 1] = path
      placement[#placement + 1] = { offset = offset + (point and point.offset or #draft.text), label = point and point.label }
    end
    text[#text + 1] = draft.text
    offset = offset + #draft.text + 2
  end
  local lines = vim.split(table.concat(text, "\n\n"), "\n", { plain = true })
  if current.text == "" and #current.attachments == 0 and not attachment.pending(buffer) then
    vim.api.nvim_buf_set_lines(buffer, 0, -1, false, lines)
  else
    lines[#lines + 1] = ""
    vim.api.nvim_buf_set_lines(buffer, 0, 0, false, lines)
  end
  attachment.insert(buffer, selection, placement)
  return true
end

---Append a quoted excerpt without replacing draft text or attachment marks.
---@param buffer integer
---@param window integer
---@param lines string[]
---@param source? string[]
function M.append_quote(buffer, window, lines, source)
  local count = vim.api.nvim_buf_line_count(buffer)
  local tail = vim.api.nvim_buf_get_lines(buffer, math.max(0, count - 2), count, true)
  local start = count
  local quote = {}
  if tail[#tail] ~= "" then
    quote[1] = ""
  elseif #tail == 1 or tail[1] == "" then
    start = count - 1
  end
  vim.list_extend(quote, source or {})
  vim.list_extend(quote, require("forge.document_commands").quote_lines(lines))
  vim.api.nvim_buf_set_lines(buffer, start, count, true, quote)
  vim.api.nvim_win_set_cursor(window, { start + #quote, 0 })
  require("forge.views.harness.layout").resize_composer(buffer, window)
  if vim.api.nvim_get_current_win() == window then vim.cmd("startinsert") end
end

---Append rows verbatim after the draft, such as a linked source fence, without
---replacing draft text or attachment marks. Leave a new line for continued input.
---@param buffer integer
---@param window integer
---@param rows string[]
function M.append_block(buffer, window, rows)
  local count = vim.api.nvim_buf_line_count(buffer)
  local tail = vim.api.nvim_buf_get_lines(buffer, math.max(0, count - 2), count, true)
  local start = count
  local block = {}
  if tail[#tail] ~= "" then
    block[1] = ""
  elseif #tail == 1 or tail[1] == "" then
    start = count - 1
  end
  vim.list_extend(block, rows)
  block[#block + 1] = ""
  vim.api.nvim_buf_set_lines(buffer, start, count, true, block)
  vim.api.nvim_win_set_cursor(window, { start + #block, 0 })
  require("forge.views.harness.layout").resize_composer(buffer, window)
  if vim.api.nvim_get_current_win() == window then vim.cmd("startinsert") end
end

---Return whether the composer still holds no work newer than this moment.
---
---Text that arrives asynchronously, such as a rejected draft or a rolled-back prompt, may replace
---the composer only when the user has not written anything since the observation: an untouched
---composer qualifies, and so does one that is empty again, because queueing a follow-up types into
---the composer and then clears it.
---@param buffer integer
---@return fun(): boolean composer_free
function M.observe(buffer)
  local observed_tick = vim.api.nvim_buf_get_changedtick(buffer)
  return function()
    if not vim.api.nvim_buf_is_valid(buffer) then return false end
    if vim.api.nvim_buf_get_changedtick(buffer) == observed_tick then return true end
    local lines = vim.api.nvim_buf_get_lines(buffer, 0, -1, false)
    return #lines == 1 and lines[1] == "" and #attachment.capture(buffer).attachments == 0
  end
end

---Clear a submitted draft from the composer at once and return its restoration.
---
---The composer empties when the user submits, not when the host answers, because a task command
---can take as long as starting a provider turn to reply and the transcript already reports work
---meanwhile. A rejected submission calls the returned function to put the draft back.
---Restoration never overwrites later composer work, as `observe` defines it.
---@param buffer integer
---@param source string[] draft lines to restore
---@param attachments ForgeAttachmentSelection[] draft attachments to restore
---@param is_current fun(): boolean whether the composer still belongs to the submitting view
---@param placement? ForgeAttachmentPlacement[]
---@return fun(check_only?: boolean): boolean restore
function M.take(buffer, source, attachments, is_current, placement)
  local draft = attachment.capture(buffer)
  if not placement and draft.placement and vim.deep_equal(attachments, draft.attachments)
    and (table.concat(source, "\n") == draft.text
      or vim.deep_equal(source, vim.api.nvim_buf_get_lines(buffer, 0, -1, false))) then
    source = vim.split(draft.text, "\n", { plain = true })
    placement = draft.placement
  end
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { "" })
  attachment.restore(buffer, {})
  local composer_free = M.observe(buffer)
  return function(check_only)
    if not (is_current() and composer_free()) then return false end
    if check_only then return true end
    vim.api.nvim_buf_set_lines(buffer, 0, -1, false, source)
    attachment.restore(buffer, attachments, placement)
    return true
  end
end

---Run a composer action after the input events that preceded its key.
---
---Neovim's terminal UI sends a bracketed paste as a queued `nvim_paste` event, but the keys after
---it through `nvim_input`, which writes the typeahead as soon as the message arrives. A paste and a
---submit key sent in one terminal write therefore reach the mapping before the paste reaches the
---buffer, and the submit sent the draft without the pasted file. The paste event is queued before
---the key is read, so one scheduled step runs every such paste first; the action then sees the
---pasted text and any import it started. A draft changed in any other way during that step, such as
---by keys typed after the submit key, is not sent, so later typing never joins the submitted text.
---
---Keys that run at once, such as an interrupt, overtake that step. `capture` records, when the key
---is pressed, the state the action must act on, and the action receives what it returned.
---@generic Captured
---@param buffer_of fun(): integer?
---@param action fun(captured: Captured?)
---@param capture? fun(): Captured
---@return fun()
function M.after_pending_paste(buffer_of, action, capture)
  return function()
    local captured = capture and capture()
    local buffer = buffer_of()
    if not (buffer and vim.api.nvim_buf_is_valid(buffer)) then action(captured) return end
    local changes = attachment.observe_changes(buffer)
    vim.schedule(function()
      if changes() == "edited" then
        require("forge.infra.notifications").warn("The draft changed while it was being sent. Review it and send it again.",
          "ForgeHarness")
        return
      end
      action(captured)
    end)
  end
end

return M
