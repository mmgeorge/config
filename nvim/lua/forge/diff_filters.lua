local M = {}

local kinds = {
  ForgeAddLineNr = "adds", ForgeDeleteLineNr = "deletes", ForgeModifyLineNr = "modified",
  ForgeInlineAddLineNr = "adds", ForgeInlineDeleteLineNr = "deletes", ForgeInlineModifyLineNr = "modified",
}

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

function M.active(choice)
  return choice.adds or choice.deletes or choice.modified or choice.comments or choice.types
end

---Add hidden source intervals before the normal fold and cursor projection.
function M.collect(source, choice, hidden)
  if not M.active(choice) then return end
  local stack = {}
  local function hide(first, last)
    if first < last then hidden[#hidden + 1] = { first = first, last = last } end
  end
  local function finish()
    local scope = table.remove(stack)
    if scope.file and not scope.recognized then return end
    local parent = stack[#stack]
    if parent and scope.recognized then parent.recognized = true end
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
    if choice.excluded_files and choice.excluded_files[node.id] then
      local file = source.fold.record[node.id]
      local last = first + entry.row_count
      if file then
        local endpoint = file.fold["end"]
        local _, start = source.sequence:position(endpoint.block)
        last = start + endpoint.position.row
      end
      hide(first, last)
    end
    local section = (meta.section or {})[1]
    local kind
    if section and type(meta.source_anchor) == "table" then
      local anchor = meta.source_anchor
      local old, new = type(anchor.before) == "table", type(anchor.after) == "table"
      kind = old and (new and "modified" or "deletes") or "adds"
    end
    -- Unloaded pages and non-text notices cannot prove that a file has no matching edits.
    local header = meta.complete_diff_file or kind or fold and entry.hunk_header and next(entry.hunk_header)
    if header and fold then
      local endpoint = fold["end"]
      local _, last = source.sequence:position(endpoint.block)
      stack[#stack + 1] = { kind = kind, first = first, last = last + endpoint.position.row,
        file = meta.complete_diff_file, recognized = kind ~= nil,
        visible = kind ~= nil and not choice[kind] and not (choice.types and meta.type_row) }
      if choice.types and meta.type_row then hide(first, last + endpoint.position.row) end
    end
    local scope = stack[#stack]
    local comments = choice.comments and comment_rows(entry)
    local changed = {}
    if not (scope and scope.kind) then
      for _, mark in ipairs(meta.visible_decoration or {}) do
        if mark.capture == "ForgeInlineAddBg" then changed[mark.range.start.row] = "adds" end
      end
      for _, gutter in ipairs(meta.gutter or {}) do
        for _, chunk in ipairs(gutter.chunk) do
          if chunk.capture == "ForgeInlineRemovedText" and not changed[gutter.position.row] then
            changed[gutter.position.row] = "deletes"
          end
          if kinds[chunk.capture] then changed[gutter.position.row] = kinds[chunk.capture] break end
        end
      end
    end
    for row = 0, entry.row_count - 1 do
      local category = scope and scope.kind or changed[row]
      if scope and category then scope.recognized = true end
      if meta.import_row and not choice["forge:show-imports"] or choice.types and meta.type_row
        or comments and comments[row] or category and choice[category] and not header then
        hide(first + row, first + row + 1)
      elseif scope and category and not choice[category] then scope.visible = true end
    end
    first = first + entry.row_count
  end
  while stack[#stack] do finish() end
end

return M
