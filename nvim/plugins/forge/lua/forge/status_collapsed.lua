local M = {}
local Sequence = require("forge.block_sequence")
local cooperative = require("forge.cooperative")
local empty = {}
local origin = { row = 0, column = 0 }
local spans = { { first = 0, last = 1, offset = 0 } }
local sign = { { row = 0, column = 0, text = "▸", capture = "Normal", priority = 200 } }
local gutter = { { position = origin, placement = "sign", priority = 200, chunk = { { text = "▸", capture = "Normal" } } } }
local metadata = { fold = empty, gutter = gutter, target = empty, editable_region = empty, decoration = empty }
local attributes = { row_count = 1, kind = "file", compact = true, metadata = metadata,
  row_layout = empty, source_overlay_row = empty, prefix_sign = sign }

-- Keep the final file of each section in the ordinary projection: section ends
-- then remain valid when the other one-row headings are inserted before it.
---@param snapshot table Native Status inventory.
---@param session ForgeStatusReplica
---@return table skeleton, table<string, integer[]> anchors, table<integer, integer> ordinal
function M.skeleton(snapshot, session)
  local anchors, section, file, ordinal = {}, {}, {}, {}
  for index, value in ipairs(snapshot.file) do
    assert(not ordinal[value.id], "duplicate status file")
    ordinal[value.id] = index
  end
  local used = {}
  for i, group in ipairs(snapshot.section) do
    local last = group.file[#group.file]
    assert(last, "empty status section")
    local endpoints, run = {}, {}
    for _, id in ipairs(group.file) do
      local value = snapshot.file[assert(ordinal[id], "section refers to missing file")]
      assert(not used[id], "duplicate file in section")
      assert(value.section == group.kind or group.kind == "unstaged" and value.section == "untracked",
        "file belongs to another section")
      used[id] = true
      run[#run + 1] = id
      local previous = session.file[id]
      local key = "file:" .. string.format("%.0f", id)
      if id == last or previous and (previous.body and previous.record.generation == value.generation
        or session.projection and session.projection.choice[key] == false) then
        anchors[key], run = run, {}
        file[#file + 1], endpoints[#endpoints + 1] = value, id
      end
    end
    section[i] = { kind = group.kind, file = endpoints }
  end
  for id in pairs(ordinal) do assert(used[id], "status file has no section") end
  return vim.tbl_extend("force", snapshot, { section = section, file = file }), anchors, ordinal
end

local function merged(entries, insertions)
  local result = {}
  for _, item in ipairs(entries) do
    local insert = insertions[item.id]
    if insert then vim.list_extend(result, insert) end
    result[#result + 1] = item
  end
  return result
end

local function sequence_entries(sequence)
  local entries = {}
  for i = 0, sequence:count() - 1 do entries[#entries + 1] = sequence:at(i) end
  return entries
end

---@param header_text fun(record: ForgeStatusFileRecord, path: string, width: integer, chunks: table): string
function M.factory(header_text)
  local compact = { __index = function(header, key)
    if key == "chunk" then
      local chunks = {}
      header_text(header.record, header.display_path, header.width, chunks)
      header.chunk = { chunks }
      return header.chunk
    elseif key == "location" then
      header.location = { kind = "file", id = header.file }
      return header.location
    end
    return attributes[key]
  end }
  return function(record, display_path, width, line)
    return setmetatable({ id = "file:" .. string.format("%.0f", record.id), file = record.id,
      record = record, display_path = display_path, width = width, text = { line } }, compact)
  end
end

---Insert validated file headings into the same row indexes used by body delivery.
---@param snapshot table
---@param prepared table
---@param initial table
---@param anchors table<string, integer[]>
---@param ordinal table<integer, integer>
---@param make_model fun(record: ForgeStatusFileRecord, index: integer): table, string
---@param make_header fun(record: ForgeStatusFileRecord, path: string, width: integer, line: string): table
function M.insert(snapshot, prepared, initial, anchors, ordinal, make_model, make_header)
  local source, physical = initial.owner.source, initial.validated
  local insertions = {}
  for anchor, ids in pairs(anchors) do
    local entries = {}
    insertions[anchor] = entries
    prepared.file[ids[#ids]].ordinal = ordinal[ids[#ids]]
    for i = 1, #ids - 1 do
      local key = ids[i]
      local index = ordinal[key]
      local model, line = make_model(snapshot.file[index], index)
      local header = make_header(model.record, model.display_path, model.width, line)
      local id = header.id
      model.header = header
      entries[i] = { id = id, entry = header }
      prepared.file[key], prepared.block[id] = model, header
      initial.entries[id] = header
      local cached = { block = header, entry = header, spans = spans, fold = empty, base = metadata }
      initial.cache[id], source.block[id] = cached, header
      if physical.block[anchor] then
        initial.owner.cache[id], initial.owner.mapping[id] = cached, spans
        physical.block[id] = header
      end
      if i % 256 == 0 then cooperative.checkpoint(256) end
    end
  end
  prepared.entries = merged(prepared.entries, insertions)
  prepared.root = Sequence.from(prepared.entries, cooperative.checkpoint, true)
  -- The skeleton's source nodes already carry every explicit fold boundary.
  source.sequence = Sequence.from(merged(sequence_entries(source.sequence), insertions), cooperative.checkpoint, true)
  source.row_count = source.sequence:rows()
  local physical_entries = merged(sequence_entries(physical.sequence), insertions)
  physical.sequence = Sequence.from(physical_entries, cooperative.checkpoint, true)
  local text, blocks, signs = {}, {}, {}
  for i, item in ipairs(physical_entries) do
    physical.position[item.id] = #text
    local block = initial.owner.cache[item.id].block
    blocks[i] = block
    if item.entry.compact then
      text[#text + 1] = block.text[1]
      signs[#text] = item.id
    else
      vim.list_extend(text, block.text)
    end
    if i % 256 == 0 then cooperative.checkpoint(256) end
  end
  initial.visible.block, initial.owner.blocks, physical.text = blocks, blocks, text
  physical.collapsed_signs = signs
  prepared.inventory = snapshot
end

return M
