local M = {}

---@type { text: string, group: string }
M.separator = { text = " · ", group = "ForgeStatusHint" }

---@class ForgeWinbarSegment
---@field text string
---@field group string

local function highlight(text, group)
  if text == "" then return "" end
  return ("%%#%s#%s%%*"):format(group, (text:gsub("%%", "%%%%")))
end

---@param segments ForgeWinbarSegment[]
---@return string, integer
local function render_segments(segments)
  local text, rendered = {}, {}
  for _, segment in ipairs(segments) do
    text[#text + 1] = segment.text
    rendered[#rendered + 1] = highlight(segment.text, segment.group)
  end
  return table.concat(rendered), vim.fn.strdisplaywidth(table.concat(text))
end

---Render the title and view status.
---@param width integer
---@param title string
---@param status? string|ForgeWinbarSegment[]
---@param right_status? ForgeWinbarSegment[]
---@param narrow_title? string
---@return string
function M.render(width, title, status, right_status, narrow_title)
  local status_segments = type(status) == "table" and status
    or { { text = status or "", group = title == "" and "ForgeStatusLabel" or "ForgeStatusHint" } }
  local rendered_status, status_width = render_segments(status_segments)
  local right, right_width = render_segments(right_status or {})
  local title_width = vim.fn.strdisplaywidth(title)
  local left = title == "" and rendered_status or highlight(title, "ForgeStatusLabel")
  local center = title == "" and "" or rendered_status
  if title_width + status_width + right_width + 7 <= width then
    return left .. "%=" .. center .. "%=" .. right
  end
  if narrow_title and title_width + right_width + 1 > width then
    left = highlight(narrow_title, "ForgeStatusLabel")
  end
  if center ~= "" then left = left .. "  " .. center end
  return "%<" .. left .. (right ~= "" and "%=" .. right or "")
end

---@param win integer
---@param title string
---@param status? string|ForgeWinbarSegment[]
---@param right_status? ForgeWinbarSegment[]
function M.apply(win, title, status, right_status)
  if not (win and vim.api.nvim_win_is_valid(win)) then return end
  local value = M.render(vim.api.nvim_win_get_width(win), title, status, right_status)
  -- Assigning an equal value still schedules a redraw of the window's status area.
  if vim.wo[win].winbar ~= value then vim.wo[win].winbar = value end
end

return M
