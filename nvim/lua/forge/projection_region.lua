local M = {}
local buffer = require("forge.buffer")
local projection = require("forge.node_projection")

-- A region owns complete blocks and all the folds it defines. Outside blocks
-- retain their IDs and mappings as the region grows or shrinks.
local function region_patch(owner, first, before, after)
  local sequence = owner.sequence
  local start = first == sequence:count() and owner.row_count or select(2, sequence:position(sequence:at(first).id))
  local patch = projection.patch({ revision = owner.revision, projection = { blocks = before } },
    { document = owner.document, revision = owner.revision + 1, block = after })
  patch.next_blocks = sequence:count() + patch.next_blocks - patch.base_blocks
  patch.next_rows = owner.row_count + patch.next_rows - patch.base_rows
  patch.base_blocks, patch.base_rows = sequence:count(), owner.row_count
  for _, edit in ipairs(patch.text_edit) do edit.start_row = edit.start_row + start end
  for _, edit in ipairs(patch.block_edit) do edit.start_block = edit.start_block + first end
  return patch
end

-- Repoint enclosing folds ending at the region's old last block. Its owner
-- can be far from the file, but the reverse endpoint index identifies it.
local function endpoints(owner, patch, before, after, inside, destinations)
  local updated = {}
  if not after[#after] then return updated end
  for _, block in ipairs(before) do
    for id in pairs(owner.fold.endpoint[block.id] or {}) do
      local record = owner.fold.record[id]
      if not inside[record.owner] and record.fold["end"].block == block.id then
        local last = destinations and destinations[id] or after[#after]
        local dest = record.fold["end"]
        if dest.block ~= last.id or dest.position.row ~= #last.text then
          local entry = owner.block[record.owner]
          local metadata = updated[record.owner]
          if not metadata then
            metadata = vim.deepcopy(entry.metadata)
            updated[record.owner] = metadata
            patch.metadata_edit[#patch.metadata_edit + 1] = { block = record.owner, row_count = entry.row_count, metadata = metadata }
          end
          for _, fold in ipairs(metadata.fold) do
            if fold.id == id then fold["end"] = { block = last.id, position = { row = #last.text, column = 0 } } end
          end
        end
      end
    end
  end
  return updated
end

---Replace a leading, trailing or explicitly indexed file region in a folded view.
---Keep source and displayed revisions unchanged: this is an editor presentation update.
function M.replace(session, before, after, trailing, file, retained_source, continuing, retained_cache)
  local owner = session.projection
  local source = owner.source
  local first = file and source.sequence:position(file) or trailing and source.sequence:count() - #before or 0
  local previous_visible, previous_id = {}, {}
  for i = 1, #before do
    local id = before[i].id
    assert(source.sequence:at(first + i - 1).id == id, "presentation region no longer matches")
    previous_id[id] = true
    if session.sequence.node[id] then
      previous_visible[#previous_visible + 1] = owner.cache[id].block
    end
  end
  local replacement = retained_source or buffer.fragment({ document = source.document, revision = source.revision, block = after }, true)
  local local_owner = projection.new(replacement)
  local_owner.inline_removals = owner.inline_removals
  local_owner.choice = owner.choice
  if retained_cache then
    for id, item in pairs(retained_cache) do local_owner.cache[id] = item end
  end
  local visible, mapping = projection.render(local_owner)
  local hidden = file and not session.sequence.node[file]
  local first_visible = file and not hidden and session.sequence:position(file)
    or trailing and session.sequence:count() - #previous_visible or 0
  local source_patch = not retained_source and region_patch(source, first, before, after)
  local physical_patch = region_patch(session, first_visible, previous_visible, visible.block)
  local source_changes, visible_changes = {}, {}
  if file then
    local source_end, visible_end = {}, {}
    if continuing then
      -- An open hunk keeps its exclusive marker even when the page also starts another hunk.
      -- Its visible endpoint is the preceding row because zero-row markers have no display block.
      local prior = {}
      for _, block in ipairs(after) do
        if continuing[block.id] then
          local id = continuing[block.id]
          source_end[id], visible_end[id] = block, prior
        end
        if local_owner.cache[block.id] then prior = local_owner.cache[block.id].block end
      end
    end
    if source_patch then source_changes = endpoints(source, source_patch, before, after, previous_id, source_end) end
    if not hidden then visible_changes = endpoints(session, physical_patch, previous_visible, visible.block, previous_id, visible_end) end
  end

  -- Preflight temporarily installs the candidate sequence. The replacement owns
  -- complete blocks, so a row read can resolve through that sequence by identity.
  local last_node, last_start, last_end
  local prepared = source_patch and buffer.preflight(source, source_patch, { read_row = function(row)
    if not last_node or row < last_start or row >= last_end then
      last_node = assert(source.sequence:locate(row))
      last_start = select(2, source.sequence:position(last_node.id))
      last_end = last_start + last_node.entry.row_count
    end
    local entry = replacement.block[last_node.id] or source.block[last_node.id]
    return entry.text[row - last_start + 1]
  end, block_text = replacement.block })
  for id, entry in pairs(prepared and prepared.block or {}) do
    entry.text = (replacement.block[id] or source.block[id]).text
  end
  local revision = session.revision
  if not hidden then
    local result = buffer.apply_projected_patch(session, physical_patch)
    assert(result.kind == "Applied", result.diagnostic or result.kind)
  end
  if source_patch then buffer.apply_fragment_patch(source, source_patch, prepared) end
  session.revision, source.revision = revision, revision
  owner.blocks = nil
  for id, metadata in pairs(source_changes) do session.source_block_cache[id].block.metadata = metadata end
  for id, metadata in pairs(visible_changes) do
    local cached = owner.cache[id]
    cached.block = vim.tbl_extend("force", cached.block, { metadata = metadata })
    cached.fold = metadata.fold
  end
  for id in pairs(previous_id) do owner.cache[id], owner.mapping[id] = nil, nil end
  local next_region_cache = retained_cache or {}
  if not hidden then
    for id, item in pairs(local_owner.cache) do
      next_region_cache[id] = { entry = item.entry, spans = item.spans, fold = item.fold, block = item.block }
      item.entry = source.block[id]
      owner.cache[id], owner.mapping[id] = item, mapping[id]
    end
  end
  return replacement, next_region_cache
end

return M
