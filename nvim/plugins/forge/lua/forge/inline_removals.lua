local M = {}

-- Only the displayed text contains old bytes. The source replica,
-- its action targets and every Git selection retain the original coordinates.
function M.insert_removed_text(text, metadata)
  local rows
  for index, gutter in ipairs(metadata.gutter) do
    local chunk = gutter.chunk[1]
    if chunk and chunk.capture == "ForgeInlineRemovedText" then
      rows = rows or {}
      local row = gutter.position.row
      rows[row] = rows[row] or {}
      local spans = rows[row]
      spans[#spans + 1] = { column = gutter.position.column, text = chunk.text, index = index }
    end
  end
  if not rows then return text end
  text = vim.list_slice(text)
  for row, spans in pairs(rows) do
    table.sort(spans, function(a, b)
      if a.column == b.column then return a.index < b.index end
      return a.column < b.column
    end)
    local line, parts, previous, offset = text[row + 1], {}, 0, 0
    for _, span in ipairs(spans) do
      parts[#parts + 1] = line:sub(previous + 1, span.column)
      parts[#parts + 1] = span.text
      span.first = span.column + offset
      span.last = span.first + #span.text
      offset = offset + #span.text
      previous = span.column
    end
    parts[#parts + 1] = line:sub(previous + 1)
    text[row + 1] = table.concat(parts)
  end
  local function shift_col(row, column, inclusive)
    local original = column
    for _, span in ipairs(rows[row] or {}) do
      if span.column > original or not inclusive and span.column == original then break end
      column = column + #span.text
    end
    return column
  end
  local function shift(position, inclusive)
    position.column = shift_col(position.row, position.column, inclusive)
  end
  for _, name in ipairs({ "target", "decoration", "visible_decoration", "source_highlight", "conceal", "source_overlay" }) do
    for _, mark in ipairs(metadata[name] or {}) do
      if type(mark[1]) == "number" then
        local empty = mark[1] == mark[3] and mark[2] == mark[4]
        mark[2] = shift_col(mark[1], mark[2], true)
        mark[4] = shift_col(mark[3], mark[4], empty)
      else
        local range = mark.range
        local empty = range.start.row == range["end"].row and range.start.column == range["end"].column
        shift(range.start, name ~= "target")
        shift(range["end"], empty and name ~= "target")
      end
    end
  end
  local kept = {}
  for _, gutter in ipairs(metadata.gutter) do
    if not gutter.chunk[1] or gutter.chunk[1].capture ~= "ForgeInlineRemovedText" then
      shift(gutter.position, false)
      kept[#kept + 1] = gutter
    end
  end
  metadata.gutter, metadata.inline_removals = kept, rows
  metadata.decoration = metadata.decoration or {}
  for row, spans in pairs(rows) do
    for _, span in ipairs(spans) do
      metadata.decoration[#metadata.decoration + 1] = { capture = "ForgeInlineRemovedText", priority = 200,
        range = { start = { row = row, column = span.first }, ["end"] = { row = row, column = span.last } } }
    end
  end
  return text
end

function M.source(metadata, row, column)
  if not metadata.inline_removals then return column end
  local offset = 0
  for _, span in ipairs(metadata.inline_removals[row] or {}) do
    if column < span.first then break end
    if column < span.last then return span.column, span end
    offset = offset + span.last - span.first
  end
  return column - offset
end

-- Clip before quoting so a characterwise selection never copies unselected bytes.
function M.copy(text, spans, column, quote)
  if not spans then return text end
  local parts, previous = {}, 0
  for _, span in ipairs(spans) do
    local first, last = math.max(0, span.first - column), math.min(#text, span.last - column)
    if first < last then
      parts[#parts + 1] = text:sub(previous + 1, first)
      if quote then parts[#parts + 1] = "~" .. text:sub(first + 1, last) .. "~" end
      previous = last
    end
  end
  parts[#parts + 1] = text:sub(previous + 1)
  return table.concat(parts)
end

return M
