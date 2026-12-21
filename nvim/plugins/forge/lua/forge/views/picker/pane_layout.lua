local PaneLayout = {}

local padding = 2
local divider = "│"
-- The window border supplies one cell of the outer padding.
local category_indent = string.rep(" ", padding - 1)

---@class ForgePickerPanes
---@field body_width integer Available width for options and fields.
---@field category_width integer Width including the category divider.
---@field divider_column? integer Display column relative to the start of the option pane.
---@field detail_width? integer Available width for wrapped details.

--- Allocate side panes before measuring the option columns.
---@param page ForgePickerPage
---@param width integer
---@return ForgePickerPanes
function PaneLayout.measure(page, width)
  local category_width = 0
  if page.category_list and width >= 60 then
    for _, label in ipairs(page.category_list) do
      local cells = #category_indent + vim.fn.strdisplaywidth(label) + padding + 1
      category_width = math.max(category_width, cells)
    end
  end

  local remaining = width - category_width
  local panes = { category_width = category_width, body_width = math.max(20, remaining - 2 * padding) }
  if page.field_details_pane and (width >= 104 or category_width > 0) then
    local column = math.floor(remaining * (category_width > 0 and 0.59 or 0.55))
    panes.divider_column = column
    panes.body_width = column - padding
    panes.detail_width = remaining - column - 1 - padding
  end
  return panes
end

--- Append visible details after scrolling so the description starts at the top of the body.
---@param view ForgePickerFrame
---@param frame ForgePickerFrame
---@param header_height integer
---@param body_rows integer
---@param offset integer
function PaneLayout.append_details(view, frame, header_height, body_rows, offset)
  local spans = view.content_span_list
  for index = 1, body_rows do
    local line = header_height + index
    local left = view.lines[line]
    local gap = math.max(0, frame.panes.divider_column - vim.fn.strdisplaywidth(left))
    local prefix = left .. string.rep(" ", gap) .. divider
    local detail_index = index + offset
    local text = prefix .. (frame.details[detail_index] or "")
    view.lines[line] = text
    spans[#spans + 1] = { line = line, first = #prefix - #divider, last = #prefix, group = "ForgePickerHint" }
    if #text > #prefix then
      spans[#spans + 1] = {
        line = line, first = #prefix, last = #text,
        group = detail_index == 1 and "ForgePickerSection"
          or frame.details_note_first and detail_index >= frame.details_note_first and "ForgePickerNote"
          or "ForgePickerText",
      }
    end
  end
end

--- Prefix visible rows and shift their byte spans by the rendered prefix length.
---@param view ForgePickerFrame
---@param frame ForgePickerFrame
---@param header_height integer
---@param body_rows integer
function PaneLayout.prepend_categories(view, frame, header_height, body_rows)
  local prefixes = {}
  for index = 1, body_rows do
    local row = header_height + index
    local label = frame.category_list[index] or ""
    local gap = frame.panes.category_width - #category_indent - vim.fn.strdisplaywidth(label) - 1
    local prefix = category_indent .. label .. string.rep(" ", gap) .. divider
    prefixes[row] = #prefix
    view.lines[row] = prefix .. view.lines[row]
  end
  for _, span in ipairs(view.content_span_list) do
    local offset = prefixes[span.line] or 0
    span.first, span.last = span.first + offset, span.last + offset
  end
  for _, range in pairs(view.primary_range) do
    local offset = prefixes[range.first] or 0
    if range.key_start then range.key_start, range.key_end = range.key_start + offset, range.key_end + offset end
    for _, span in ipairs(range.spans or {}) do
      span.first, span.last = span.first + offset, span.last + offset
      if span.edit_start then span.edit_start = span.edit_start + offset end
    end
  end
  for index = 1, body_rows do
    local row = header_height + index
    local spans = view.content_span_list
    spans[#spans + 1] = {
      line = row, first = 0, last = prefixes[row],
      group = index == frame.category_index and "ForgePickerSelected" or "ForgePickerHint",
    }
  end
end

return PaneLayout
