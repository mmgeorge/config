local M = {}
local buffer = require("forge.buffer")

-- Copy retained spans by reference. Patches list base ranges in descending order.
local function splice(previous, edits, start, removed, inserted)
  local result, first = {}, 1
  for index = #edits, 1, -1 do
    local edit = edits[index]
    local last = edit[start]
    if first <= last then vim.list_extend(result, previous, first, last) end
    for _ = 1, #edit[inserted] do result[#result + 1] = false end
    first = last + edit[removed] + 1
  end
  if first <= #previous then vim.list_extend(result, previous, first, #previous) end
  return result
end

--- Retains validated source blocks between plan deliveries.
---@param state {fragment?: ForgeBufferFragment, anchor?: table<string, table>, blocks?: table[], rows?: table[]}
---@param delivery ForgePlanReviewUpdate
---@return table snapshot
---@return table[] source
---@return ForgeBufferFragment fragment
---@return table? prepared
function M.apply(state, delivery, before_commit)
  assert(type(delivery.source_edit) == "table", "Plan review source anchors are missing")
  local fragment, prepared = state.fragment, nil
  local changed, blocks, source = {}, {}, {}
  if delivery.snapshot then
    assert(not fragment, "Plan review updates must use patches")
    fragment = buffer.fragment(delivery.snapshot, true)
    for id in pairs(fragment.block) do changed[id] = true end
  else
    assert(fragment, "Plan review initial snapshot is missing")
    local patch = delivery.patch
    if patch and patch ~= vim.NIL then
      prepared = buffer.prepare_fragment_patch(fragment, patch)
      if before_commit then before_commit(prepared) end
      blocks = splice(state.blocks, patch.block_edit, "start_block", "removed_blocks", "inserted")
      source = splice(state.rows, patch.text_edit, "start_row", "removed_rows", "text")
      buffer.apply_fragment_patch(fragment, patch, prepared)
      for id in pairs(prepared.block) do changed[id] = true end
    else
      blocks, source = state.blocks, vim.list_slice(state.rows)
    end
  end
  local anchor = state.anchor or {}
  local function invalidate(id)
    local block = assert(id:match("^(.*):%d+$"), "Invalid plan review row identity")
    if fragment.block[block] then changed[block] = true end
  end
  for _, id in ipairs(delivery.source_edit.remove) do anchor[id] = nil invalidate(id) end
  for _, row in ipairs(delivery.source_edit.upsert) do anchor[row.id] = row invalidate(row.id) end
  local snapshot = { document = fragment.document, revision = fragment.revision, block = blocks }
  for identity in pairs(changed) do
    local node = fragment.sequence.node[identity]
    local index, first = fragment.sequence:position(identity)
    blocks[index + 1] = { id = node.id, text = node.entry.text, metadata = node.entry.metadata }
    for position, text in ipairs(node.entry.text) do
      local id = node.id .. ":" .. (position - 1)
      local retained = assert(anchor[id], "Plan review source anchor is missing: " .. id)
      local target
      for _, candidate in ipairs(node.entry.metadata.target) do
        if candidate.range.start.row <= position - 1 and position - 1 <= candidate.range["end"].row
          and (position - 1 < candidate.range["end"].row or candidate.range["end"].column > 0)
        then target = candidate.id break end
      end
      source[first + position] = { id = id, text = text, block = node.id, position = { row = position - 1, column = 0 },
        metadata = node.entry.metadata, target = target, source_line = retained.source_line,
        test = retained.test, test_change = retained.test_change, test_file = retained.test_file,
        test_summary = retained.test_summary, check = retained.check, file_path = retained.file_path,
        walkthrough_file = retained.walkthrough_file,
        walkthrough_note = retained.walkthrough_note }
    end
  end
  state.blocks, state.rows = blocks, source
  state.fragment, state.anchor = fragment, anchor
  return snapshot, source, fragment, prepared
end

return M
