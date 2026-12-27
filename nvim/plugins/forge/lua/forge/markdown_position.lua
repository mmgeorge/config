local M = {}
local buffer_position = require("forge.buffer_position")

---@class ForgeMarkdownPosition
---@field row integer
---@field column integer

---@class ForgeMarkdownSegment
---@field display {start: ForgeMarkdownPosition, ["end"]: ForgeMarkdownPosition}
---@field source {start: integer, ["end"]: integer}
---@field cell? integer
---@field join? string

---@class ForgeMarkdownAnchor
---@field offset integer Authored byte offset.
---@field cell? integer Authored start of the owning table cell.
---@field segment_column integer Offset into a displayed replacement.
---@field at_end boolean The captured byte was the exclusive end of its display segment.

---@param segments ForgeMarkdownSegment[]?
---@param row integer
---@param column integer
---@param nearest? boolean Allow viewport anchors in layout padding.
---@return ForgeMarkdownAnchor?
function M.capture(segments, row, column, nearest)
  local selected, distance
  for _, segment in ipairs(segments or {}) do
    local first, last = segment.display.start, segment.display["end"]
    if first.row == row then
      if first.column <= column and column < last.column then
        selected = segment
        break
      end
      local gap = math.max(first.column - column, column - last.column, 0)
      if nearest and (distance == nil or gap < distance) then
        selected, distance = segment, gap
      end
    end
  end
  if not selected then return end
  local first, last = selected.display.start.column, selected.display["end"].column
  local relative = math.max(0, math.min(last - first, column - first))
  local source_width = selected.source["end"] - selected.source.start
  return {
    offset = selected.source.start
      + (source_width == last - first and relative or (relative == last - first and source_width or 0)),
    cell = selected.cell,
    segment_column = relative,
    at_end = relative == last - first,
  }
end

---@param segments ForgeMarkdownSegment[]?
---@param anchor ForgeMarkdownAnchor
---@param previous_row integer
---@return ForgeMarkdownPosition?
function M.resolve(segments, anchor, previous_row)
  local selected, distance, row_distance, same_cell
  for _, segment in ipairs(segments or {}) do
    local matches = segment.cell == anchor.cell
    if matches or not same_cell then
      local first, last = segment.source.start, segment.source["end"]
      local gap = math.max(first - anchor.offset, anchor.offset - last + (anchor.at_end and 0 or 1), 0)
      local row_gap = math.abs(segment.display.start.row - previous_row)
      if distance == nil or (matches and not same_cell) or gap < distance
        or (gap == distance and row_gap < row_distance) then
        selected, distance, row_distance, same_cell = segment, gap, row_gap, matches
      end
    end
  end
  if not selected then return end
  local first, last = selected.display.start, selected.display["end"]
  local width = last.column - first.column
  local source_width = selected.source["end"] - selected.source.start
  local relative = anchor.offset - selected.source.start
  if source_width ~= width and relative >= 0 then
    relative = relative >= source_width and width or anchor.segment_column
  end
  return { row = first.row, column = first.column + math.max(0, math.min(width, relative)) }
end

local function cell_at(segments, position)
  for index, segment in ipairs(segments) do
    local first, last = segment.display.start, segment.display["end"]
    if segment.cell and first.row == position.row and first.column <= position.column and position.column < last.column then
      return index, segment.cell
    end
  end
end

local function write_yank(event, text, row_count, first_fragment)
  local register = event.regname == "" and '"' or event.regname:lower()
  if event.regname:match("^[A-Z]$") then
    -- The event carries the already appended register. Keep its earlier rows and any
    -- previous text that Neovim joined to the selection's first physical row.
    local rows = vim.list_slice(event.regcontents)
    local first_row = #rows - row_count + 1
    local prefix = rows[first_row]
    if not prefix or not vim.endswith(prefix, first_fragment) then return end
    rows[first_row] = prefix:sub(1, #prefix - #first_fragment) .. text
    for index = #rows, first_row + 1, -1 do rows[index] = nil end
    vim.fn.setreg(register, rows, event.regtype)
  else
    vim.fn.setreg(register, text, "v")
  end
end

---Replace the native yank with the selected cell fragments and their authored wrap whitespace.
---@param session table
---@param event {operator: string, regtype: string, regname: string, regcontents: string[], visual: boolean}
function M.yank_cell(session, event)
  if event.operator ~= "y" or #event.regcontents < 2 then return end
  local append = event.regname:match("^[A-Z]$") ~= nil
  if event.visual and vim.fn.visualmode() ~= "v" or not append and event.regtype ~= "v" then return end
  local buffer = session.buffer
  local first = vim.api.nvim_buf_get_mark(buffer, "[")
  local last = vim.api.nvim_buf_get_mark(buffer, "]")
  if first[1] == 0 or first[1] >= last[1] then return end
  local start = buffer_position.locate(session, first[1] - 1, first[2])
  local finish = buffer_position.locate(session, last[1] - 1, last[2])
  if not start or not finish or start.block ~= finish.block then return end
  local segments = session.block[start.block].metadata.markdown_segment
  if not segments then return end
  local from, cell = cell_at(segments, start.position)
  local through, last_cell = cell_at(segments, finish.position)
  if not from or not through or cell ~= last_cell then return end
  local content, first_fragment = {}, ""
  local display_end = #event.regcontents[#event.regcontents]
  local rows = vim.api.nvim_buf_get_lines(buffer, first[1] - 1, last[1], true)
  for index = from, through do
    local segment = segments[index]
    if segment.cell == cell then
      local lower, upper = segment.display.start, segment.display["end"]
      local start_column = index == from and first[2] or lower.column
      local end_column = upper.column
      if lower.row == finish.position.row then end_column = math.min(end_column, display_end) end
      if index > from then content[#content + 1] = segment.join or "" end
      local line = rows[lower.row - start.position.row + 1]
      if index == from then first_fragment = line:sub(start_column + 1) end
      content[#content + 1] = line:sub(start_column + 1, end_column)
    end
  end
  write_yank(event, table.concat(content), last[1] - first[1] + 1, first_fragment)
end

return M
