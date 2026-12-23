---Parse the line numbers and changes used by the check review picker.
local M = {}

---@class ForgeParsedHunkLine
---@field prefix string
---@field code string
---@field old_line? integer
---@field new_line? integer

---@class ForgeParsedHunk
---@field new_start integer
---@field new_count integer
---@field lines ForgeParsedHunkLine[]
---@field gutter {old_width:integer, new_width:integer}

local parse_hunk, parse_range

---Keep each file's hunks separate so adjacent files never share context.
---@param source string
---@return {hunks: ForgeParsedHunk[]}[]
function M.parse_unified_diff(source)
  local blocks = {}
  local block
  local lines = vim.split(source, "\n", { plain = true })
  local index = 1
  while index <= #lines do
    local line = lines[index]
    if line:match("^diff %-%-git ") or line:match("^%-%-%- ") then
      block = nil
    elseif line:match("^@@ ") then
      if not block then
        block = { hunks = {} }
        blocks[#blocks + 1] = block
      end
      local hunk
      hunk, index = parse_hunk(lines, index)
      block.hunks[#block.hunks + 1] = hunk
    end
    index = index + 1
  end
  return blocks
end

parse_hunk = function(lines, index)
  local before, after = lines[index]:match("^@@ %-(%d+,?%d*) %+(%d+,?%d*) @@")
  local old_line, old_count = parse_range(before)
  local new_line, new_count = parse_range(after)
  local gutter = {
    old_width = math.max(3, #tostring(old_line + math.max(0, old_count - 1))),
    new_width = math.max(3, #tostring(new_line + math.max(0, new_count - 1))),
  }
  local hunk = { new_start = new_line, new_count = new_count, gutter = gutter, lines = {} }
  local old_end, new_end = old_line + old_count, new_line + new_count
  while index < #lines and (old_line < old_end or new_line < new_end) do
    local text = lines[index + 1]
    local prefix = text:sub(1, 1)
    if prefix == "\\" then
      -- A missing final newline marker belongs to the preceding row.
    elseif prefix == " " or prefix == "-" or prefix == "+" then
      local row = { prefix = prefix, code = text:sub(2) }
      if prefix ~= "+" then
        row.old_line = old_line
        old_line = old_line + 1
      end
      if prefix ~= "-" then
        row.new_line = new_line
        new_line = new_line + 1
      end
      hunk.lines[#hunk.lines + 1] = row
    else
      break
    end
    index = index + 1
  end
  while #hunk.lines > 0 do
    local last = hunk.lines[#hunk.lines]
    if last.prefix ~= " " or not last.code:match("^%s*$") then break end
    hunk.lines[#hunk.lines] = nil
  end
  return hunk, index
end

parse_range = function(range)
  if not range then return 0, 0 end
  local start, count = range:match("^(%d+),?(%d*)$")
  return tonumber(start), tonumber(count) or 1
end

return M
