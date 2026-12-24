local M = {}
local buffer_document = require("forge.buffer")
local namespace = vim.api.nvim_create_namespace("ForgeHarnessStickyPrompt")

---@class ForgeStickyPrompt
---@field set_visible fun(visible: boolean)
---@field refresh fun()
---@field close fun()

---@class ForgePromptHeader
---@field window integer
---@field buffer integer
---@field row integer
---@field column integer
---@field width integer
---@field text? string
---@field highlight? string

---Resolve the opening of the top visible exchange, even inside a nested tool or a steer.
---@param document table
---@param window integer
---@return string? text
---@return string? highlight
local function opening(document, window)
  local top = vim.fn.line("w0", window)
  local bar = vim.wo[window].winbar ~= "" and 1 or 0
  if top <= 1 or vim.api.nvim_win_get_height(window) - bar < 2 then return end
  if vim.api.nvim_get_current_win() == window then
    -- The header shares the first screen row with the transcript. Give that
    -- row back when the cursor or a Visual or Select range reaches it.
    if vim.api.nvim_win_get_cursor(window)[1] == top then return end
    if vim.fn.mode():find("^[vV\22sS\19]") and vim.fn.line("v") <= top then return end
  end
  local location = buffer_document.locate(document, top - 1, 0)
  local block = location and document.block[location.block]
  local exchange = block and block.metadata.transcript_exchange
  if type(exchange) ~= "string" then return end
  local id = exchange .. ":prompt"
  local prompt = document.block[id]
  if not prompt or prompt.row_count == 0 or prompt.metadata.transcript_exchange ~= exchange then return end
  local metadata = prompt.metadata
  local layout = metadata.layout
  local marker = layout and layout ~= vim.NIL and layout.marker
  if not marker or marker == vim.NIL or marker.capture ~= "ForgeHarnessPrompt" then return end
  local _, start = document.sequence:position(id)
  local row = buffer_document.physical_row(document, start)
  if not row or row >= top - 1 then return end
  local text = metadata.prompt_preview or vim.api.nvim_buf_get_lines(document.buffer, row, row + 1, false)[1]
  if type(text) ~= "string" then return end
  return marker.text .. " " .. text:gsub("^● ", ""), metadata.marker_highlight or marker.capture
end

---@param header ForgePromptHeader
local function close(header)
  if vim.api.nvim_win_is_valid(header.window) then vim.api.nvim_win_close(header.window, true) end
end

---@param window integer
---@param header ForgePromptHeader?
---@param text string
---@param highlight string
---@return ForgePromptHeader
local function show(window, header, text, highlight)
  local width = vim.api.nvim_win_get_width(window)
  local position = vim.api.nvim_win_get_position(window)
  local row = position[1] + (vim.wo[window].winbar ~= "" and 1 or 0)
  local column = position[2]
  local config = { relative = "editor", row = row, col = column, width = width, height = 1,
    style = "minimal", border = "none", focusable = false, mouse = false, zindex = 10 }
  if not header or not vim.api.nvim_win_is_valid(header.window) then
    local buffer = vim.api.nvim_create_buf(false, true)
    vim.bo[buffer].bufhidden = "wipe"
    vim.bo[buffer].filetype = "ForgeHarnessPromptHeader"
    config.noautocmd = true
    local float = vim.api.nvim_open_win(buffer, false, config)
    vim.wo[float].wrap = false
    vim.wo[float].winbar = ""
    vim.wo[float].winhighlight = "NormalFloat:Normal"
    header = { window = float, buffer = buffer, row = row, column = column, width = width }
  elseif header.width ~= width or header.row ~= row or header.column ~= column then
    vim.api.nvim_win_set_config(header.window, config)
    header.row, header.column, header.width = row, column, width
  end
  if text ~= header.text or highlight ~= header.highlight then
    vim.bo[header.buffer].modifiable = true
    vim.api.nvim_buf_set_lines(header.buffer, 0, -1, false, { text })
    vim.bo[header.buffer].modifiable = false
    vim.api.nvim_buf_set_extmark(header.buffer, namespace, 0, 0, {
      id = 1, end_col = #text, hl_group = highlight,
    })
    header.text, header.highlight = text, highlight
  end
  return header
end

---Keep a separate header for each visible transcript window. Scroll events and
---document updates can arrive together, so read the viewport only at publication.
---@param document table
---@param group integer
---@param enabled boolean
---@return ForgeStickyPrompt
function M.attach(document, group, enabled)
  ---@type table<integer, ForgePromptHeader>
  local headers = {}
  local closed, scheduled = false, false
  local function publish()
    scheduled = false
    if closed then return end
    local visible = {}
    if enabled and document.status == "Applied" and vim.api.nvim_buf_is_valid(document.buffer) then
      for _, window in ipairs(vim.fn.win_findbuf(document.buffer)) do
        if vim.api.nvim_win_get_tabpage(window) == vim.api.nvim_get_current_tabpage()
          and vim.api.nvim_win_get_config(window).relative == "" then
          local text, highlight = opening(document, window)
          if text and highlight then
            visible[window] = true
            headers[window] = show(window, headers[window], text, highlight)
          end
        end
      end
    end
    for window, header in pairs(headers) do
      if not visible[window] then
        headers[window] = nil
        close(header)
      end
    end
  end
  local function refresh()
    if closed or scheduled then return end
    if not next(headers) and (not enabled or vim.fn.bufwinid(document.buffer) == -1) then return end
    scheduled = true
    vim.schedule(publish)
  end
  vim.api.nvim_create_autocmd({ "WinScrolled", "WinResized", "WinClosed", "TabEnter", "WinEnter", "ModeChanged" },
    { group = group, callback = refresh })
  vim.api.nvim_create_autocmd({ "CursorMoved", "BufWinEnter", "BufWinLeave" },
    { group = group, buffer = document.buffer, callback = refresh })
  refresh()
  local function set_visible(visible)
    if visible == enabled then return end
    enabled = visible
    refresh()
  end
  return { refresh = refresh, set_visible = set_visible, close = function()
    closed = true
    for _, header in pairs(headers) do close(header) end
    headers = {}
  end }
end

return M
