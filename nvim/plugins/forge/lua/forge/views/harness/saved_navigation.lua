local M = {}
local layout = require("forge.views.harness.layout")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local session_open = require("forge.views.harness.session_open")
local saved_transcript = require("forge.views.harness.saved_transcript")

---@param view ForgeSavedTranscriptView
---@param window integer
function M.attach(view, window)
  saved_transcript.attach(view, window, function() M.retry(view) end)
end

---@param view ForgeSavedTranscriptView
---@param focus boolean
local function attach_tab(view, focus)
  local origin = vim.api.nvim_get_current_win()
  vim.cmd("tabnew")
  local placeholder = vim.api.nvim_get_current_buf()
  M.attach(view, vim.api.nvim_get_current_win())
  if #vim.fn.win_findbuf(placeholder) == 0 and vim.api.nvim_buf_is_valid(placeholder)
    and vim.api.nvim_buf_get_name(placeholder) == "" and not vim.bo[placeholder].modified then
    vim.api.nvim_buf_delete(placeholder, { force = true })
  end
  if not focus and vim.api.nvim_win_is_valid(origin) then vim.api.nvim_set_current_win(origin) end
end

---@param view ForgeSavedTranscriptView
---@param from_tab integer
function M.open_tab(view, from_tab)
  attach_tab(view, vim.api.nvim_get_current_tabpage() == from_tab)
end

---Find the displayed saved transcript for a session.
---@param session_id string
---@return ForgeSavedTranscriptView?
function M.find(session_id)
  for _, tab in ipairs(vim.api.nvim_list_tabpages()) do
    local view = saved_transcript.in_tab(tab)
    if view and view.session.id == session_id and saved_transcript.is_displayed(view) then return view end
  end
end

---@param view ForgeSavedTranscriptView
---@param result table
---@param on_open? fun(state: ForgeHarnessPresentationState)
---@param on_execution_settled? fun(ready: boolean, failure?: string)
local function activate_live(view, result, on_open, on_execution_settled)
  local destination = assert(view.destination)
  local window = destination.window
  local focus = vim.api.nvim_get_current_tabpage() == destination.tab
  local retained = session.harness_by_id[result.session.id]
  local retained_elsewhere = retained and retained.transcript_win and vim.api.nvim_win_is_valid(retained.transcript_win)
  local state = retained and not retained_elsewhere and retained or session.new_harness_state()
  local key = retained_elsewhere and view.transcript.document or result.session.id
  local transcript = state.transcript_buf and vim.api.nvim_buf_is_valid(state.transcript_buf)
    and state.transcript_buf or layout.create_transcript_buffer(key)
  local composer, composer_window = layout.open_composer(window, key)
  saved_transcript.release(view, true)
  vim.api.nvim_win_set_buf(window, transcript)
  if vim.api.nvim_buf_is_valid(destination.buffer) then
    vim.api.nvim_buf_delete(destination.buffer, { force = true })
  end
  layout.configure_transcript_window(window)
  layout.attach_auto_height(composer, composer_window)
  layout.attach_scroll_boundary(transcript, window)
  state.transcript_buf, state.transcript_win, state.timeline_tab = transcript, window, destination.tab
  state.composer_buf, state.composer_win = composer, composer_window
  require("forge.views.harness.session_navigation").activate(result, {
    state = state, source_state = state, open_mode = "current", focus = focus, on_open = on_open,
    on_execution_settled = on_execution_settled,
  })
  if retained_elsewhere and retained.transcript_win == window then
    layout.detach(transcript, composer)
    if vim.api.nvim_buf_is_valid(transcript) then vim.api.nvim_buf_delete(transcript, { force = true }) end
    if vim.api.nvim_buf_is_valid(composer) then vim.api.nvim_buf_delete(composer, { force = true }) end
  end
end

---@param view ForgeSavedTranscriptView
---@param options? ForgeHarnessSessionResume
function M.retry(view, options)
  if not saved_transcript.is_displayed(view) then return end
  local function failed(failure)
    if options and options.on_failed then options.on_failed(failure)
    else notifications.error(failure, "Saved transcript") end
  end
  session_open.open({
    destination = assert(view.destination),
    expected_id = view.session.id,
    live = function(result)
      activate_live(view, result, options and options.on_open, view.on_execution_settled)
    end,
    saved = function(result, current, settle)
      saved_transcript.replace(view, result, current, function(failure)
        settle()
        if failure then failed(failure) return end
        if options and options.on_saved then options.on_saved(view) end
      end)
    end,
    failed = failed,
  }, false)
end

return M
