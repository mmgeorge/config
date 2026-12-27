local M = {}

local block_location, before_or_equal, native_block

---@class ForgeBlockLocation
---@field block string
---@field position {row: integer, column: integer}
---@field target? string
---@field display_indent? integer

---Resolve a position in the displayed block, never an action's source coordinates.
---@param session table
---@param row integer
---@param column integer
---@return ForgeBlockLocation?
function M.display_location(session, row, column)
  if session.decoration_location then return session.decoration_location(row) end
  return block_location(session, row, column)
end

---Resolve a command target, which may use unfiltered source coordinates.
---@param session table
---@param row integer
---@param column integer
---@return ForgeBlockLocation?
function M.locate(session, row, column)
  if session.locate then return session.locate(row, column) end
  return block_location(session, row, column)
end

---Select the first matching target in native metadata order at an exact source position.
---@param targets {id: string, range: {start: {row: integer, column: integer}, ["end"]: {row: integer, column: integer}}}[]
---@param position {row: integer, column: integer}
---@return string?
function M.target_at(targets, position)
  for _, target in ipairs(targets) do
    if before_or_equal(target.range.start, position) and not before_or_equal(target.range["end"], position) then
      return target.id
    end
  end
end

---Map a generated row through source layout or preceding native drafts.
---@param session table
---@param row integer Canonical generated source row.
---@return integer
function M.physical_row(session, row)
  if session.physical_row then return session.physical_row(row) end
  local native = session.editable and session.editable.native
  if not native then return row end
  local delta, preceding = 0, -1
  for region, anchor in pairs(native.anchor) do
    local owner = session.region_owner[region]
    if owner then
      local _, start = session.sequence:position(owner)
      for _, metadata in ipairs(session.block[owner].metadata.editable_region) do
        local finish = start + metadata.range["end"].row
        if metadata.id == region and finish < row and finish > preceding then
          delta, preceding = anchor.finish.row - finish, finish
        end
      end
    end
  end
  return row + delta
end

---Map a canonical source column into its displayed row.
---@param session table
---@param row integer Canonical generated source row.
---@param column integer Canonical byte column.
---@return integer
function M.physical_column(session, row, column)
  return session.physical_column and session.physical_column(row, column) or column
end

---Map a visible block position back to its unfiltered source.
---@param session table
---@param block string
---@param position {row: integer, column: integer}
---@return {row: integer, column: integer}
function M.source_position(session, block, position)
  local mapping = session.block_view and session.block_view.mapping[block]
  if not mapping then return position end
  for _, span in ipairs(mapping) do
    if position.row >= span.offset and position.row < span.offset + span.last - span.first then
      return { row = span.first + position.row - span.offset, column = position.column }
    end
  end
  return position
end

---Unlike cursor relocation, an annotation requires its exact source row.
function M.exact_position(mapping, block, row)
  local spans = mapping[block]
  if spans then return M.mapped_row(spans, row) end
end

function M.contains_source_row(owner, block, row)
  return M.exact_position(owner.mapping, block, row) ~= nil
end

---Find the nearest visible row, preferring the preceding span in a gap.
function M.visible_position(mapping, block, row)
  local previous
  for _, span in ipairs(mapping[block] or {}) do
    if row >= span.first and row < span.last then return span.offset + row - span.first end
    if row < span.first then return previous or span.offset end
    previous = span.offset + span.last - span.first - 1
  end
  return previous
end

function M.mapped_row(mapping, row)
  for _, span in ipairs(mapping) do
    if row >= span.first and row < span.last then return span.offset + row - span.first end
  end
end

function before_or_equal(left, right)
  return left.row < right.row or (left.row == right.row and left.column <= right.column)
end

---@param session table
---@param row integer
---@param column integer
---@return ForgeBlockLocation?
function block_location(session, row, column)
  local node, start
  if session.editable and session.editable.native then
    node, start = native_block(session, row)
  else
    node = session.sequence:locate(row)
    if node then start = select(2, session.sequence:position(node.id)) end
  end
  if not node then return end
  local position = { row = row - start, column = column }
  return { block = node.id, position = position, target = M.target_at(node.entry.metadata.target, position) }
end

-- Drafts can shift block starts. Find the last start at or before the physical row.
function native_block(session, row)
  local low, high = 0, session.sequence:count() - 1
  local selected, start
  while low <= high do
    local index = math.floor((low + high) / 2)
    local candidate = session.sequence:at(index)
    local _, source_row = session.sequence:position(candidate.id)
    local physical = M.physical_row(session, source_row)
    if physical <= row then
      selected, start = candidate, physical
      low = index + 1
    else
      high = index - 1
    end
  end
  return selected, start
end

return M
