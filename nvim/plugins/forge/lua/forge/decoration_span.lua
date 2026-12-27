local M = {}

---Decode compact and expanded spans into the same half-open byte range and capture.
---@param span table
---@param capture_table string[]?
---@return integer, integer, integer, integer, string, integer
function M.fields(span, capture_table)
  if type(span[1]) == "number" then
    return span[1], span[2], span[3], span[4], capture_table[span[5] + 1], span[6]
  end
  local range = span.range
  return range.start.row, range.start.column, range["end"].row, range["end"].column, span.capture, span.priority
end

function M.start_row(span)
  if type(span[1]) == "number" then return span[1] end
  return span.range.start.row
end

function M.end_row(span)
  if type(span[1]) == "number" then
    return span[3] - (span[4] == 0 and 1 or 0)
  end
  local finish = span.range["end"]
  return finish.row - (finish.column == 0 and 1 or 0)
end

return M
