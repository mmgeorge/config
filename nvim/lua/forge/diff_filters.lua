local M = {}

local kinds = { ForgeAddLineNr = "adds", ForgeDeleteLineNr = "deletes", ForgeModifyLineNr = "modified" }

-- A line containing code and a trailing comment is still a code line.
local function comment_rows(entry)
  local rows = {}
  for _, mark in ipairs(entry.metadata.visible_decoration or {}) do
    if mark.capture:match("^@comment[%.]?") then
      local first, last = mark.range.start, mark.range["end"]
      local text = entry.text[first.row + 1]
      if text and not text:sub(1, first.column):find("%S")
        and (last.row > first.row or not text:sub(last.column + 1):find("%S")) then rows[first.row] = true end
    end
  end
  return rows
end

---Add hidden source intervals before the normal fold and cursor projection.
function M.collect(source, choice, hidden)
  if not (choice.adds or choice.deletes or choice.modified or choice.comments or choice.types) then return end
  local stack = {}
  local function hide(first, last)
    if first < last then hidden[#hidden + 1] = { first = first, last = last } end
  end
  local function finish()
    local scope = table.remove(stack)
    if not scope.visible then hide(scope.first, scope.last)
    elseif stack[#stack] then stack[#stack].visible = true end
  end
  local first = 0
  for index = 0, source.sequence:count() - 1 do
    local node = source.sequence:at(index)
    local entry = node.entry
    local meta = entry.metadata
    while stack[#stack] and first >= stack[#stack].last do finish() end
    local fold = (meta.fold or {})[1]
    local section = (meta.section or {})[1]
    local kind
    if section and type(meta.source_anchor) == "table" then
      local anchor = meta.source_anchor
      local old, new = type(anchor.before) == "table", type(anchor.after) == "table"
      kind = old and (new and "modified" or "deletes") or "adds"
    end
    local header = kind or fold and entry.hunk_header and next(entry.hunk_header)
    if header and fold then
      local endpoint = fold["end"]
      local _, last = source.sequence:position(endpoint.block)
      stack[#stack + 1] = { kind = kind, first = first, last = last + endpoint.position.row,
        visible = kind ~= nil and not choice[kind] and not (choice.types and meta.type_row) }
      if choice.types and meta.type_row then hide(first, last + endpoint.position.row) end
    end
    local scope = stack[#stack]
    local comments = choice.comments and comment_rows(entry)
    local changed = {}
    if not (scope and scope.kind) then
      for _, gutter in ipairs(meta.gutter or {}) do
        for _, chunk in ipairs(gutter.chunk) do
          if kinds[chunk.capture] then changed[gutter.position.row] = kinds[chunk.capture] break end
        end
      end
    end
    for row = 0, entry.row_count - 1 do
      local category = scope and scope.kind or changed[row]
      if choice.types and meta.type_row or comments and comments[row] or category and choice[category] and not header then
        hide(first + row, first + row + 1)
      elseif scope and category and not choice[category] then scope.visible = true end
    end
    first = first + entry.row_count
  end
  while stack[#stack] do finish() end
end

return M
