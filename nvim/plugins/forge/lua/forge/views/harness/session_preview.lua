local SessionPreview = {}

local buffer = require("forge.buffer")
local input = require("forge.input")
local notifications = require("forge.infra.notifications")
local perf = require("forge.infra.perf")
local layout = require("forge.views.harness.layout")

---@class ForgeSessionPreviewTiming
---@field started integer
---@field received integer
---@field request_id integer?
---@field session_id string

local active = nil

-- The preview draws in a float over the transcript window instead of in that window. The window
-- keeps its transcript buffer, view, folds, and host view throughout, because swapping the buffer
-- closed the transcript's host view, which discards the user's expanded sections, and stripped
-- the presentation the view owns. The float sits below every picker.
local preview_zindex = 60

---@param preview table
---@return boolean
local function show(preview)
  local transcript_win = preview.transcript_win
  if not vim.api.nvim_win_is_valid(transcript_win) then return false end
  local height = preview.visible_height and preview.visible_height - 1
    or vim.api.nvim_win_get_height(transcript_win)
  local position = vim.api.nvim_win_get_position(transcript_win)
  local winbar_height = vim.wo[transcript_win].winbar ~= "" and 1 or 0
  -- The float starts at the transcript's first text row. Its blank bottom border covers the
  -- gap above the picker, even when the calling transcript has text on that row.
  local config = { relative = "editor", row = position[1] + winbar_height, col = position[2],
    width = vim.api.nvim_win_get_width(transcript_win), height = height,
    border = preview.visible_height and { "", "", "", "", "", " ", "", "" } or "none",
    focusable = false, mouse = false, zindex = preview_zindex }
  if preview.window and vim.api.nvim_win_is_valid(preview.window) then
    vim.api.nvim_win_set_config(preview.window, config)
  else
    config.style = "minimal"
    preview.window = vim.api.nvim_win_call(transcript_win, function()
      return vim.api.nvim_open_win(preview.buffer, false, config)
    end)
    local window = preview.window
    if preview.view then input.close(preview.view) end
    layout.configure_transcript_window(window)
    preview.view = layout.open_transcript_view(preview.transcript, window)
    vim.wo[window].winhighlight = "NormalFloat:Normal,FloatBorder:Normal"
    layout.attach_scroll_boundary(preview.buffer, window)
  end
  -- Measure one row past the viewport to distinguish an exact fit from overflow.
  local content_height = vim.api.nvim_win_text_height(preview.window, { max_height = height + 1 }).all
  if content_height <= height then
    vim.api.nvim_win_call(preview.window, function()
      local first = preview.transcript.sequence:count() > 0 and preview.transcript.sequence:at(0)
      local fill = preview.transcript.show_exchange_timestamps and first and first.entry.metadata.exchange_opened_at_ms and 1 or 0
      vim.fn.winrestview({ lnum = 1, col = 0, curswant = 0, topline = 1, topfill = fill, skipcol = 0 })
    end)
  else
    layout.position_tail(preview.buffer, preview.window)
  end
  if preview.status_view and not preview.status_suspended then
    preview.status_suspended = true
    preview.status_view:suspend(true)
  end
  return true
end

---@param preview table
local function hide(preview)
  preview.pending = nil
  if preview.view then input.close(preview.view) end
  preview.view = nil
  if preview.window and vim.api.nvim_win_is_valid(preview.window) then vim.api.nvim_win_close(preview.window, true) end
  preview.window = nil
  if preview.status_suspended then
    preview.status_suspended = false
    preview.status_view:suspend(false)
  end
end

---Prepare a preview over `transcript_win`; nothing is drawn until a snapshot is rendered.
---@param transcript_win integer
---@param status_view? HarnessStatusView Status split hidden while another session is previewed.
---@return table
function SessionPreview.open(transcript_win, status_view)
  SessionPreview.close()
  local transcript = buffer.open("session-preview", { filetype = "ForgeHarness", source_layout = true,
    notice = function(diagnostic) notifications.error(diagnostic, "Session preview") end })
  layout.configure_transcript_buffer(transcript.buffer)
  active = {
    status_view = status_view,
    transcript_win = transcript_win,
    buffer = transcript.buffer,
    transcript = transcript,
  }
  return active
end

local function apply_pending(preview)
  local pending = preview.pending
  if not pending or preview.applying then return end
  local function current()
    return active == preview and preview.pending == pending and (not pending.is_current or pending.is_current())
  end
  preview.applying = true
  local timing = pending.timing
  local apply_started = timing and perf.now()
  buffer.apply_async(preview.transcript, pending.snapshot, current, function(result)
    preview.applying = false
    if active ~= preview then return end
    if preview.pending ~= pending then
      apply_pending(preview)
      return
    end
    local still_current = current()
    preview.pending = nil
    if not still_current then return end
    if result.kind ~= "Applied" then hide(preview) return end
    local render_started = timing and perf.now()
    preview.visible_height = pending.visible_height
    vim.b[preview.buffer].forge_transcript_guides = pending.snapshot.show_transcript_guides
    require("forge.timestamps").set_visible(preview.transcript, pending.snapshot.show_exchange_timestamps ~= false)
    if show(preview) and timing then
      local finished = perf.now()
      perf.event("harness", "session.preview.shown", { request_id = timing.request_id, session_id = timing.session_id,
        elapsed_ms = perf.elapsed_ms(timing.started, finished),
        apply_wait_ms = perf.elapsed_ms(timing.received, apply_started),
        buffer_apply_ms = perf.elapsed_ms(apply_started, render_started),
        render_ms = perf.elapsed_ms(render_started, finished),
        rows = vim.api.nvim_buf_line_count(preview.buffer) })
    end
  end)
end

---@param transcript_win? integer
---@return boolean
function SessionPreview.is_open(transcript_win)
  return active ~= nil and (transcript_win == nil or active.transcript_win == transcript_win)
end

---Show a saved session from the top when it fits. The preview reserves a blank row above the
---picker and scrolls to the latest rows when the conversation exceeds the available space.
---@param snapshot table
---@param visible_height? integer Rows from the transcript window's top edge that the picker leaves
---  uncovered. Omit when nothing covers the window.
---@param is_current? fun(): boolean Whether the picker still highlights the requested session.
---@param timing? ForgeSessionPreviewTiming
function SessionPreview.render(snapshot, visible_height, is_current, timing)
  if not active or not vim.api.nvim_buf_is_valid(active.buffer) then return end
  if visible_height and visible_height < 2 then hide(active) return end
  local has_text = vim.iter(snapshot.block):any(function(block)
    return vim.iter(block.text):any(function(line) return vim.trim(line) ~= "" end)
  end)
  if not has_text then
    snapshot = { document = snapshot.document, revision = snapshot.revision, block = { {
      id = "empty-preview", text = { "", "  This session has no exchanges yet." },
      metadata = { decoration = {}, target = {}, editable_region = {} },
    } } }
  end
  active.pending = { snapshot = snapshot, visible_height = visible_height, is_current = is_current, timing = timing }
  apply_pending(active)
end

---Remove the preview while the highlighted entry needs none, such as the current session, whose
---own transcript is already on screen.
function SessionPreview.hide()
  if active then hide(active) end
end

function SessionPreview.close()
  local preview = active
  active = nil
  if not preview then return end
  hide(preview)
  buffer.close(preview.transcript)
end

return SessionPreview
