local M = {}

local client = require("forge.client")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local keymaps = require("forge.shared.keymaps")
local attachment = require("forge.views.harness.attachment")

---@return ForgeHarnessPresentationState
local function state() return session.harness end

---@param harness ForgeHarnessPresentationState
---@param draft string|ForgePromptDraft
local function replace_buffer(harness, draft)
  if type(draft) == "string" then draft = { text = draft, attachments = {} } end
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

---@param harness ForgeHarnessPresentationState
local function reset_navigation(harness)
  harness.prompt_history_index = 0
  harness.prompt_history_draft = nil
  harness.prompt_recall_browse = nil
end

---@param harness ForgeHarnessPresentationState
---@param prompt_list (string|ForgePromptDraft)[]
local function adopt_history(harness, prompt_list)
  local selected = harness.prompt_history[harness.prompt_history_index]
  local occurrence = 0
  if selected then
    for index = harness.prompt_history_index, #harness.prompt_history do
      if vim.deep_equal(selected, harness.prompt_history[index]) then occurrence = occurrence + 1 end
    end
  end
  harness.prompt_history = vim.deepcopy(prompt_list)
  if not selected then return end
  for index = #harness.prompt_history, 1, -1 do
    if vim.deep_equal(selected, harness.prompt_history[index]) then
      occurrence = occurrence - 1
      if occurrence == 0 then
        harness.prompt_history_index = index
        return
      end
    end
  end
  reset_navigation(harness)
end

---@param prompt_list (string|ForgePromptDraft)[]?
---@return nil
function M.replace(prompt_list)
  adopt_history(state(), prompt_list or {})
end

---@param harness ForgeHarnessPresentationState
function M.clear(harness)
  harness.prompt_history = {}
  harness.prompt_recall, harness.prompt_recall_writes = nil, nil
  reset_navigation(harness)
end

---Adopt the history mode only from a snapshot accepted by the session view.
---@param harness ForgeHarnessPresentationState
---@param recall boolean
---@param prompt_list (string|ForgePromptDraft)[]?
---@param owner_changed boolean
function M.apply_snapshot(harness, recall, prompt_list, owner_changed)
  if recall ~= (harness.prompt_recall == true) or recall and owner_changed then M.clear(harness) end
  harness.prompt_recall = recall
  if not recall and prompt_list then adopt_history(harness, prompt_list) end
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
    reset_navigation(harness)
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
  if shown ~= harness.prompt_history_index then
    harness.prompt_history_index = shown
    local draft = shown == 0 and assert(harness.prompt_history_draft) or browse.entries[shown].draft
    replace_buffer(harness, draft)
    browse.changedtick = vim.api.nvim_buf_get_changedtick(browse.buffer)
  end
  if browse.target == 0 then
    reset_navigation(harness)
    return
  end
  if browse.exhausted or shown == browse.target or browse.pending or harness.prompt_recall_writes then return end
  local last = browse.entries[#browse.entries]
  local before = last and last.cursor
  browse.pending = true
  client.request({ session_id = browse.session_id, method = "session.prompt.history.recall", params = { before = before } },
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
        browse.target = harness.prompt_history_index
      end
      advance_recall(harness, browse)
    end)
end

---Wait for pending prompt writes before reading the newest durable recall entry.
---@param harness ForgeHarnessPresentationState
---@return (fun(): boolean)? settle
function M.track_admission(harness)
  if not harness.prompt_recall then return end
  reset_navigation(harness)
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
---@return nil
function M.record(entry)
  local harness = state()
  local draft
  if type(entry) == "table" then
    draft = { text = entry.text, attachments = entry.attachments or {}, placement = entry.placement }
  else
    draft = attachment.capture(harness.composer_buf)
    if vim.trim(draft.text) == entry then
      draft.placement = attachment.placement_for_text(draft, entry)
      draft.text = entry
    elseif draft.text ~= entry then
      draft = { text = entry, attachments = {} }
    end
  end
  local settled = M.track_admission(harness)
  if not settled then
    table.insert(harness.prompt_history, 1, draft)
    reset_navigation(harness)
  end
  client.request({ session_id = harness.session.id, method = "session.prompt.history.record",
    params = { text = draft.text, attachments = draft.attachments } }, function(result, request_error)
    if settled and not settled() then return end
    if request_error then
      notifications.error(request_error, "Harness prompt history")
      return
    end
    if result and not settled and not harness.prompt_recall then adopt_history(harness, result) end
  end)
end

---@return nil
function M.previous()
  local harness = state()
  local browse = harness.prompt_recall and current_recall(harness) or nil
  if harness.prompt_history_index == 0 then
    local buf = harness.composer_buf
    if buf and vim.api.nvim_buf_is_valid(buf)
        and (vim.api.nvim_buf_line_count(buf) > 1 or vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] ~= "") then
      replay_native("<Up>")
      return
    end
    if not harness.prompt_recall and #harness.prompt_history == 0 then return end
    if not browse then harness.prompt_history_draft = attachment.capture(harness.composer_buf) end
  end
  if harness.prompt_recall then
    if not browse then
      local buf = harness.composer_buf
      if not (harness.session and buf and vim.api.nvim_buf_is_valid(buf)) then return end
      browse = {
        buffer = buf, changedtick = vim.api.nvim_buf_get_changedtick(buf), selection = session.harness_selection(),
        session_id = harness.session.id, runtime_epoch = harness.runtime_epoch, host_generation = client.host_get_generation(),
        target = 0, entries = {},
      }
      harness.prompt_recall_browse = browse
    end
    if not browse.exhausted then browse.target = browse.target + 1
    else browse.target = math.min(browse.target + 1, #browse.entries) end
    advance_recall(harness, browse)
    return
  end
  if harness.prompt_history_index >= #harness.prompt_history then return end
  harness.prompt_history_index = harness.prompt_history_index + 1
  replace_buffer(harness, harness.prompt_history[harness.prompt_history_index])
end

---@return nil
function M.next()
  local harness = state()
  local browse = harness.prompt_recall and current_recall(harness) or nil
  if browse then
    browse.target = browse.target - 1
    advance_recall(harness, browse)
    return
  end
  if harness.prompt_history_index == 0 then
    replay_native("<Down>")
    return
  end
  harness.prompt_history_index = harness.prompt_history_index - 1
  local text = harness.prompt_history_index == 0
      and (harness.prompt_history_draft or { text = "", attachments = {} })
      or harness.prompt_history[harness.prompt_history_index]
  replace_buffer(harness, text)
end

---@param buf integer
---@return nil
function M.attach(buf)
  local harness = state()
  local group = vim.api.nvim_create_augroup("ForgeHarnessPromptHistory" .. buf, { clear = true })
  local namespace = vim.api.nvim_create_namespace("ForgeHarnessPromptHistory" .. buf)
  local navigation_keys = {}
  for _, command in ipairs({ "history_previous", "history_next" }) do
    for _, key in ipairs(keymaps.view_keys_for("harness", command)) do
      navigation_keys[vim.keycode(key)] = true
    end
  end
  vim.on_key(function(_, typed)
    if (harness.prompt_history_index > 0 or harness.prompt_recall_browse) and typed ~= "" and not navigation_keys[typed]
        and vim.api.nvim_get_current_buf() == buf then
      reset_navigation(harness)
    end
  end, namespace)
  vim.api.nvim_create_autocmd({ "BufLeave", "WinLeave" }, {
    group = group,
    buffer = buf,
    callback = function() reset_navigation(harness) end,
  })
  vim.api.nvim_create_autocmd("BufWipeout", {
    group = group,
    buffer = buf,
    once = true,
    callback = function()
      reset_navigation(harness)
      vim.on_key(nil, namespace)
    end,
  })
  vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI", "TextChangedP" }, {
    group = group,
    buffer = buf,
    callback = function()
      if harness.prompt_recall then
        current_recall(harness)
        return
      end
      local selected = harness.prompt_history[harness.prompt_history_index]
      local current = attachment.capture(buf)
      local expected_text = type(selected) == "table" and selected.text or selected
      local expected_attachments = type(selected) == "table" and selected.attachments or {}
      if harness.prompt_history_index > 0
        and (current.text ~= expected_text or not vim.deep_equal(current.attachments, expected_attachments)) then
        reset_navigation(harness)
      end
    end,
  })
end

return M
