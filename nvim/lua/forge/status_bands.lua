local M = {}
local buffer = require("forge.buffer")
local projection = require("forge.node_projection")

local function segment(sequence, first, last, read)
  local result = {}
  for index = first, last - 1 do result[#result + 1] = read(sequence:at(index)) end
  return result
end

-- Each representative in the small candidate stands for a consecutive run of
-- committed files. Never enumerate its text, folds, marks or loaded bodies.
local function gaps(sequence, target, bands, last_block, read, visit)
  local index = {}
  for i, block in ipairs(target) do index[block.id] = i end
  local old, new = 0, 1
  local function gap(stop, next_index)
    if stop ~= old or next_index ~= new then
      visit(old, segment(sequence, old, stop, read), vim.list_slice(target, new, next_index - 1))
    end
  end
  for _, band in ipairs(bands) do
    local next_first = index[band.last]
    if next_first then
      local first = sequence:position(band.first)
      assert(first >= old and next_first >= new, "status retained runs overlap")
      gap(first, next_first)
      local previous_last, next_last = last_block(band.last)
      old, new = sequence:position(previous_last) + 1, assert(index[next_last]) + 1
    else
      assert(not sequence.node[band.first], "visible status membership differs")
    end
  end
  gap(sequence:count(), #target + 1)
end

local function reverse(list)
  for i = 1, math.floor(#list/2) do
    local other = #list + 1 - i
    list[i], list[other] = list[other], list[i]
  end
end

local function patch(owner, target, bands, last_block, read)
  local sequence = owner.sequence
  local result = { document = owner.document, base = owner.revision, next = owner.revision + 1,
    base_rows = owner.row_count, next_rows = owner.row_count, base_blocks = sequence:count(), next_blocks = sequence:count(),
    text_edit = {}, block_edit = {}, metadata_edit = {}, removed_block = {} }
  local removed, inserted = {}, {}
  gaps(sequence, target, bands, last_block, read, function(first, before, after)
    local local_patch = projection.patch({ revision = owner.revision, projection = { blocks = before } },
      { document = owner.document, revision = result.next, block = after })
    local start = first == sequence:count() and owner.row_count or select(2, sequence:position(sequence:at(first).id))
    result.next_rows = result.next_rows + local_patch.next_rows - local_patch.base_rows
    result.next_blocks = result.next_blocks + local_patch.next_blocks - local_patch.base_blocks
    for i = #local_patch.text_edit, 1, -1 do
      local edit = local_patch.text_edit[i]
      edit.start_row = edit.start_row + start
      result.text_edit[#result.text_edit+1] = edit
    end
    for i = #local_patch.block_edit, 1, -1 do
      local edit = local_patch.block_edit[i]
      edit.start_block = edit.start_block + first
      result.block_edit[#result.block_edit+1] = edit
      for _, id in ipairs(edit.inserted) do inserted[id] = true end
    end
    for _, id in ipairs(local_patch.removed_block) do removed[id] = true end
    vim.list_extend(result.metadata_edit, local_patch.metadata_edit)
  end)
  for id in pairs(removed) do if not inserted[id] then result.removed_block[#result.removed_block+1] = id end end
  reverse(result.text_edit)
  reverse(result.block_edit)
  return result
end

local function endpoint(owner, id)
  local fold = owner.fold.record[id]
  return fold and fold.fold["end"].block or id
end

function M.apply(session, prepared, source, entries, cache, regions, plan)
  local projection_owner = session.projection
  local original = projection_owner.source
  local fragment = buffer.fragment(source, true)
  local candidate = projection.new(fragment)
  candidate.inline_removals = projection_owner.inline_removals
  candidate.choice = projection_owner.choice
  local visible, mapping = projection.render(candidate)
  local source_patch = patch(original, source.block, plan.bands,
    function(id) return endpoint(original, id), endpoint(fragment, id) end,
    function(node) return session.source_block_cache[node.id].block end)
  local physical_patch = patch(session, visible.block, plan.bands,
    function(id)
      local local_fold = candidate.cache[id].fold
      for _, fold in ipairs(local_fold) do if fold.id == id then return endpoint(session, id), fold["end"].block end end
      return endpoint(session, id), id
    end, function(node) return projection_owner.cache[node.id].block end)
  local logical = {}
  gaps(session.root, prepared.entries, plan.bands, function(id) return id, id end, function(node) return node end,
    function(first, before, after)
      logical[#logical+1] = { first = first, remove = #before, insert = after }
    end)
  local validated = buffer.preflight(original, source_patch, { read_row = function(row)
    local node = assert(original.sequence:locate(row))
    local entry = fragment.block[node.id] or original.block[node.id]
    return entry.text[row - select(2, original.sequence:position(node.id)) + 1]
  end })
  for id, entry in pairs(validated.block) do entry.text = (fragment.block[id] or original.block[id]).text end
  local annotated
  if #physical_patch.block_edit > 0 then
    local result
    if session.render_folded then
      -- Inline cards own the physical text. Give their renderer the new folded
      -- sequence, never write logical Status offsets into the annotated buffer.
      local blocks, first = {}, 0
      for i = #physical_patch.block_edit, 0, -1 do
        local edit = physical_patch.block_edit[i]
        local last = edit and edit.start_block or session.sequence:count()
        for j = first, last - 1 do blocks[#blocks + 1] = projection_owner.cache[session.sequence:at(j).id].block end
        if edit then
          for _, id in ipairs(edit.inserted) do blocks[#blocks + 1] = candidate.cache[id].block end
          first = last + edit.removed_blocks
        end
      end
      annotated = { document = session.document, revision = plan.fields.revision, block = blocks }
    else
      result = buffer.apply_projected_patch(session, physical_patch)
      assert(result.kind == "Applied", result.diagnostic or result.kind)
    end
  end
  -- The card renderer resolves anchors while drawing. Install their new file
  -- handles and row mapping inside its commit, after it captures the old view.
  local function adopt_rows()
    buffer.apply_fragment_patch(original, source_patch, validated)
    for i = #logical, 1, -1 do
      local edit = logical[i]
      session.root:splice(edit.first, edit.remove, {})
    end
    local offset = 0
    for _, edit in ipairs(logical) do
      session.root:splice(edit.first + offset, 0, edit.insert)
      offset = offset + #edit.insert - edit.remove
    end
    for _, section in ipairs({ "unstaged", "staged", "conflicted", "ignored" }) do
      local id = "section:" .. section
      local previous, following = session.source_fold.record[id], prepared.fold.record[id]
      local before = previous and previous.fold["end"].block
      local after = following and following.fold["end"].block
      if before ~= after then
        if before then session.root:fold_boundary(before, "end:" .. id) end
        if after then session.root:fold_boundary(after, "end:" .. id, following.fold["end"].position.row, -1) end
      end
    end
    for _, id in ipairs(physical_patch.removed_block) do projection_owner.cache[id], projection_owner.mapping[id] = nil, nil end
    for _, edit in ipairs(physical_patch.metadata_edit) do
      local item = candidate.cache[edit.block]
      item.entry = original.block[edit.block]
      projection_owner.cache[edit.block], projection_owner.mapping[edit.block] = item, mapping[edit.block]
    end
    projection_owner.blocks = nil
    local function retire(id)
      local prior = session.source_block_cache[id]
      if prior then for _, fold in ipairs(prior.block.metadata.fold or {}) do session.source_fold.record[fold.id] = nil end end
      session.source_block_cache[id], session.source_entry[id], session.body_owner[id] = nil, nil, nil
    end
    for _, id in ipairs(source_patch.removed_block) do retire(id) end
    for _, edit in ipairs(source_patch.metadata_edit) do retire(edit.block) end
    for _, edit in ipairs(source_patch.metadata_edit) do
      local id = edit.block
      session.source_block_cache[id], session.source_entry[id] = cache[id], entries[id]
      session.body_owner[id] = prepared.body_owner[id]
      for _, fold in ipairs(cache[id].block.metadata.fold or {}) do session.source_fold.record[fold.id] = prepared.fold.record[fold.id] end
    end
    for id in pairs(plan.removed) do session.file[id] = nil end
    for id in pairs(plan.changed) do session.file[id] = prepared.file[id] end
    require("forge.status_inventory").confirm(session, plan.confirmed)
    for _, child in ipairs(plan.previous_children or {}) do
      for _, id in ipairs(child) do session.file[id] = nil end
    end
    for id, model in pairs(prepared.file) do if model.owner then session.file[id] = model end end
    session.presentation_regions = regions
    session.revision, original.revision = plan.fields.revision, plan.fields.revision
    session.inventory = require("forge.status_inventory").snapshot(session, plan.fields)
    session.publication_revision = session.publication_revision + 1
  end
  if annotated then
    local applied = buffer.apply_projected_snapshot(session, annotated, function()
      adopt_rows()
      session.render_folded(annotated)
    end)
    assert(applied.kind == "Applied", applied.diagnostic or applied.kind)
  else
    adopt_rows()
  end
  if session.issues_editor then session.issues_editor.sync() end
  return { kind = "Applied", revision = session.revision, edits = #physical_patch.text_edit,
    metadata_edits = #physical_patch.metadata_edit }
end

return M
