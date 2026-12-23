--- Format the check review's unified diff as highlighted picker rows.
local M = {}
local diff_parse = require("forge.render.diff_parse")
local append_group, line_row

---@param source string
---@return ForgePickerContent[]
function M.rows(source)
  local rows = {}
  for _, block in ipairs(diff_parse.parse_unified_diff(source)) do
    local group, previous_end
    for _, hunk in ipairs(block.hunks) do
      if #hunk.lines > 0 then
        if not group or hunk.new_start > previous_end + 1 then
          if group then append_group(rows, group) end
          group = { hunks = {}, old_width = 3, new_width = 3 }
        end
        group.hunks[#group.hunks + 1] = hunk
        group.old_width = math.max(group.old_width, hunk.gutter.old_width)
        group.new_width = math.max(group.new_width, hunk.gutter.new_width)
        previous_end = hunk.new_start + math.max(hunk.new_count - 1, 0)
      end
    end
    if group then append_group(rows, group) end
  end
  return rows
end

append_group = function(rows, group)
  local emitted_context = {}
  for _, hunk in ipairs(group.hunks) do
    for _, line in ipairs(hunk.lines) do
      if line.prefix ~= " " or not emitted_context[line.new_line] then
        rows[#rows + 1] = line_row(line, group.old_width, group.new_width)
        if line.prefix == " " then emitted_context[line.new_line] = true end
      end
    end
  end
end

line_row = function(line, old_width, new_width)
  local background, sign
  if line.prefix == "+" then background, sign = "ForgeAddBg", "ForgeAddLineNr" end
  if line.prefix == "-" then background, sign = "ForgeDeleteBg", "ForgeDeleteLineNr" end
  local old_text = line.old_line and ("%" .. old_width .. "d"):format(line.old_line) or string.rep(" ", old_width)
  local new_text = line.new_line and ("%" .. new_width .. "d"):format(line.new_line) or string.rep(" ", new_width)
  local old_group = line.old_line and (line.prefix == "-" and sign or "ForgeContextLineNr") or background
  local new_group = line.new_line and (line.prefix == "+" and sign or "ForgeContextLineNr") or background
  local spans, offset = {}, 0
  local function span(width, highlight)
    if highlight then spans[#spans + 1] = { first = offset, last = offset + width, group = highlight } end
    offset = offset + width
  end
  span(old_width, old_group)
  span(2, background)
  span(new_width, new_group)
  span(2, background)
  span(1, sign or background)
  span(1, background)
  return {
    text = old_text .. "  " .. new_text .. "  " .. line.prefix .. " " .. line.code,
    spans = spans, preformatted = true, group = background or "ForgePickerText",
  }
end

return M
