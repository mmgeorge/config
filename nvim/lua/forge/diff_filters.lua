local M = {}
local show_imports = "forge:show-imports"

function M.toggle_imports(choice)
  choice[show_imports] = not choice[show_imports]
end

local kinds = {
  ForgeAddLineNr = "adds", ForgeDeleteLineNr = "deletes", ForgeModifyLineNr = "modified",
  ForgeInlineAddLineNr = "adds", ForgeInlineDeleteLineNr = "deletes", ForgeInlineModifyLineNr = "modified",
}

-- A line containing code and a trailing comment is still a code line.
local function comment_rows(entry)
  local rows = {}
  local capture_table = entry.metadata.capture_table
  for _, mark in ipairs(entry.metadata.visible_decoration or {}) do
    local first_row, first_col, last_row, last_col, capture
    if type(mark[1]) == "number" then
      first_row, first_col, last_row, last_col, capture = mark[1], mark[2], mark[3], mark[4], capture_table[mark[5] + 1]
    else
      first_row, first_col = mark.range.start.row, mark.range.start.column
      last_row, last_col, capture = mark.range["end"].row, mark.range["end"].column, mark.capture
    end
    if capture and capture:match("^@comment[%.]?") then
      local text = entry.text[first_row + 1]
      if text and not text:sub(1, first_col):find("%S")
        and (last_row > first_row or not text:sub(last_col + 1):find("%S")) then rows[first_row] = true end
    end
  end
  return rows
end

function M.active(choice)
  return choice.adds or choice.deletes or choice.modified or choice.comments or choice.types
end

-- An import-only hunk disappears with its imports, but the file stays
-- available for the import toggle when no other filter is active.
local function import_hunk(source, record)
  local heading = source.block[record.owner]
  if not heading.hunk_header or not heading.hunk_header[record.fold.start.row] then return false end
  local endpoint = record.fold["end"]
  local _, last = source.sequence:position(endpoint.block)
  last = last + endpoint.position.row
  local index, first = source.sequence:position(record.owner)
  first = first + heading.row_count
  local found = false
  while first < last do
    index = index + 1
    local entry = source.sequence:at(index).entry
    if entry.metadata.import_row then found = true
    elseif entry.row_count > 0 and not entry.hunk_gap then return false end
    first = first + entry.row_count
  end
  return found
end

-- Suppressing imports by default must not leave an expanded file with no body.
local function import_only_end(source, node, index)
  local record = source.fold.record[node.id]
  if not record then return end
  local last = source.sequence:position(record.fold["end"].block)
  local found = false
  for i = index + 1, last do
    local entry = source.sequence:at(i).entry
    if entry.metadata.import_row then found = true
    elseif entry.row_count > 0 and not entry.hunk_gap and not (entry.hunk_header and next(entry.hunk_header)) then return end
  end
  if found then return last end
end

---Collect every filter exclusion in unfiltered block coordinates.
function M.collect(source, choice, hidden)
  local active = M.active(choice) or choice.excluded_files ~= nil
  local hide_imports = not choice[show_imports]
  if not active and not hide_imports then return false end
  local compact = active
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
    elseif parent and not scope.excluded then parent.visible = true end
  end
  local next_row, reveal_until = 0, -1
  for index = 0, source.sequence:count() - 1 do
    local node = source.sequence:at(index)
    local entry = node.entry
    local meta = entry.metadata
    if meta.complete_diff_file and not active and choice[show_imports] == nil then
      reveal_until = import_only_end(source, node, index) or -1
    end
    local suppress_imports = hide_imports and index > reveal_until
    local first = next_row
    next_row = first + entry.row_count
    local block_hidden = suppress_imports and meta.import_row or choice.types and meta.type_row
    if block_hidden then hide(first, first + entry.row_count) compact = true end
    local record = suppress_imports and source.fold.record[node.id]
    if record and import_hunk(source, record) then
      local endpoint = record.fold["end"]
      local _, last = source.sequence:position(endpoint.block)
      hide(first, last + endpoint.position.row)
    end
    if not active then goto next_block end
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
        visible = false, excluded = block_hidden }
      if block_hidden then hide(first, last + endpoint.position.row) end
    end
    local scope = stack[#stack]
    local comments = choice.comments and comment_rows(entry)
    local changed = {}
    if not (scope and scope.kind) then
      local capture_table = meta.capture_table
      for _, mark in ipairs(meta.visible_decoration or {}) do
        local row, capture
        if type(mark[1]) == "number" then
          row, capture = mark[1], capture_table[mark[5] + 1]
        else
          row, capture = mark.range.start.row, mark.capture
        end
        if capture == "ForgeInlineAddBg" then changed[row] = "adds" end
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
      if block_hidden or comments and comments[row] or category and choice[category] and not header then
        hide(first + row, first + row + 1)
      elseif scope and category and not choice[category] then scope.visible = true end
    end
    ::next_block::
  end
  while stack[#stack] do finish() end
  return compact
end

return M
