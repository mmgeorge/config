local rpc = require("forge.rpc")
local M = {}

local client = require("forge.client")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local keymap_setup = require("forge.shared.keymap_setup")
local attachment = require("forge.shared.prompt.attachment")

---@param harness ForgeHarnessPresentationState
---@param draft ForgePromptDraft
local function replace_buffer(harness, draft)
  local text = draft.text
  local buf = harness.composer_buf
  if not (buf and vim.api.nvim_buf_is_valid(buf)) then return end
  local last_row = vim.api.nvim_buf_line_count(buf) - 1
  local last = vim.api.nvim_buf_get_lines(buf, last_row, last_row + 1, false)[1]
  vim.api.nvim_buf_set_text(buf, 0, 0, last_row, #last, vim.split(text, "\n", { plain = true }))
  attachment.restore(buf, draft.attachments, draft.placement)
  local win = harness.composer_win
  if win and vim.api.nvim_win_is_valid(win) and vim.api.nvim_win_get_buf(win) == buf then
    local line_list = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
    vim.api.nvim_win_set_cursor(win, { #line_list, #line_list[#line_list] })
  end
end

---@param key string
local function replay_native(key)
  vim.api.nvim_feedkeys(vim.keycode(key), "ni", false)
end

---Discard navigation and pending writes when the view changes owners.
---@param harness ForgeHarnessPresentationState
function M.clear(harness)
  harness.prompt_recall_browse, harness.prompt_recall_writes = nil, nil
end

---@class ForgePromptRecallEntry
---@field cursor string
---@field draft ForgePromptDraft

---@class ForgePromptRecallBrowse
---@field buffer integer
---@field changedtick integer
---@field selection integer
---@field session_id string
---@field runtime_epoch string?
---@field host_generation integer
---@field target integer
---@field shown integer
---@field draft ForgePromptDraft
---@field entries ForgePromptRecallEntry[]
---@field pending? boolean
---@field exhausted? boolean

---@param harness ForgeHarnessPresentationState
---@param browse ForgePromptRecallBrowse
---@return boolean
local function owns_recall(harness, browse)
  return harness.prompt_recall_browse == browse
    and harness.session ~= nil and harness.session.id == browse.session_id
    and harness.runtime_epoch == browse.runtime_epoch
    and client.host_get_generation() == browse.host_generation
    and session.selected_harness() == harness and session.harness_selection() == browse.selection
    and harness.composer_buf == browse.buffer and vim.api.nvim_get_current_buf() == browse.buffer
    and vim.api.nvim_buf_is_valid(browse.buffer) and vim.api.nvim_buf_get_changedtick(browse.buffer) == browse.changedtick
end

---@param harness ForgeHarnessPresentationState
---@return ForgePromptRecallBrowse?
local function current_recall(harness)
  local browse = harness.prompt_recall_browse
  if browse and not owns_recall(harness, browse) then
    harness.prompt_recall_browse = nil
    return nil
  end
  return browse
end

---Show all requested movement for which drafts are available, then fetch one older entry.
---@param harness ForgeHarnessPresentationState
---@param browse ForgePromptRecallBrowse
local function advance_recall(harness, browse)
  if not owns_recall(harness, browse) then return end
  local shown = math.min(browse.target, #browse.entries)
  if shown ~= browse.shown then
    browse.shown = shown
    local draft = shown == 0 and browse.draft or browse.entries[shown].draft
    replace_buffer(harness, draft)
    browse.changedtick = vim.api.nvim_buf_get_changedtick(browse.buffer)
  end
  if browse.target == 0 then
    harness.prompt_recall_browse = nil
    return
  end
  if browse.exhausted or shown == browse.target or browse.pending or harness.prompt_recall_writes then return end
  local last = browse.entries[#browse.entries]
  local before = last and last.cursor
  browse.pending = true
  rpc.session.prompt_history_recall({ before = before },
    function(result, request_error)
      if not owns_recall(harness, browse) then return end
      browse.pending = false
      local entry = type(result) == "table" and result.entry
      if not request_error and entry == vim.NIL then
        browse.exhausted = true
        browse.target = #browse.entries
      elseif not request_error and type(entry) == "table"
        and type(entry.cursor) == "string" and entry.cursor ~= "" and entry.cursor ~= before
        and type(entry.draft) == "table" and type(entry.draft.text) == "string"
        and type(entry.draft.attachments) == "table" then
        browse.entries[#browse.entries + 1] = entry
      else
        notifications.error(request_error or "Invalid prompt history response", "Harness prompt history")
        browse.target = browse.shown
      end
      advance_recall(harness, browse)
    end)
end

---Wait for pending prompt writes before reading the newest durable recall entry.
---@param harness ForgeHarnessPresentationState
---@return fun(): boolean settle
function M.track_admission(harness)
  harness.prompt_recall_browse = nil
  local writes = harness.prompt_recall_writes or { count = 0 }
  writes.count = writes.count + 1
  harness.prompt_recall_writes = writes
  return function()
    if harness.prompt_recall_writes ~= writes then return false end
    writes.count = writes.count - 1
    if writes.count == 0 then
      harness.prompt_recall_writes = nil
      local browse = current_recall(harness)
      if browse then advance_recall(harness, browse) end
    end
    return true
  end
end

---Record a prompt as the newest history entry.
---
---A string takes its attachments from the composer when the composer still shows that text. A
---draft, such as one saved outside the composer, is recorded as given.
---@param entry string|ForgePromptDraft
---@param target_state? ForgeHarnessPresentationState
---@return nil
function M.record(entry, target_state)
  local harness = target_state or session.harness
  local draft
  if type(entry) == "table" then
    draft = entry
  else
    local composer = attachment.capture(harness.composer_buf)
    local matches = composer.text == entry or vim.trim(composer.text) == entry
    draft = { text = entry, attachments = matches and composer.attachments or {} }
  end
  local settled = M.track_admission(harness)
  local request = { text = draft.text, attachments = draft.attachments or {} }
  rpc.active.prompt_history_record(harness.session.id, request, function(_, request_error)
    if settled() and request_error then
      notifications.error(request_error, "Harness prompt history")
    end
  end)
end

---@return nil
function M.previous()
  local harness = session.harness
  local buf = harness.composer_buf
  if not (buf and vim.api.nvim_buf_is_valid(buf)) then return end
  local browse = current_recall(harness)
  if not browse and (vim.api.nvim_buf_line_count(buf) > 1 or vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] ~= "") then
    replay_native("<Up>")
    return
  end
  if not browse then
    if not harness.session then return end
    browse = {
      buffer = buf, changedtick = vim.api.nvim_buf_get_changedtick(buf), selection = session.harness_selection(),
      session_id = harness.session.id, runtime_epoch = harness.runtime_epoch, host_generation = client.host_get_generation(),
      target = 0, shown = 0, draft = attachment.capture(buf), entries = {},
    }
    harness.prompt_recall_browse = browse
  end
  if browse.exhausted and browse.target == #browse.entries then return end
  browse.target = browse.target + 1
  advance_recall(harness, browse)
end

---@return nil
function M.next()
  local harness = session.harness
  local browse = current_recall(harness)
  if not browse then
    replay_native("<Down>")
    return
  end
  browse.target = browse.target - 1
  advance_recall(harness, browse)
end

---@param buf integer
---@return nil
function M.attach(buf)
  local harness = session.harness
  local group = vim.api.nvim_create_augroup("ForgeHarnessPromptHistory" .. buf, { clear = true })
  local namespace = vim.api.nvim_create_namespace("ForgeHarnessPromptHistory" .. buf)
  local navigation_keys = {}
  for _, command in ipairs({ "history_previous", "history_next" }) do
    for _, key in ipairs(keymap_setup.view_keys_for("harness", command)) do
      navigation_keys[vim.keycode(key)] = true
    end
  end
  vim.on_key(function(_, typed)
    if harness.prompt_recall_browse and typed ~= "" and not navigation_keys[typed]
        and vim.api.nvim_get_current_buf() == buf then
      harness.prompt_recall_browse = nil
    end
  end, namespace)
  vim.api.nvim_create_autocmd({ "BufLeave", "WinLeave" }, {
    group = group,
    buffer = buf,
    callback = function() harness.prompt_recall_browse = nil end,
  })
  vim.api.nvim_create_autocmd("BufWipeout", {
    group = group,
    buffer = buf,
    once = true,
    callback = function()
      harness.prompt_recall_browse = nil
      vim.on_key(nil, namespace)
    end,
  })
  vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI", "TextChangedP" }, {
    group = group,
    buffer = buf,
    callback = function() current_recall(harness) end,
  })
end

return M
