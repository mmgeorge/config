-- Addresses in the visible Status projection. All rows here are zero based.
local M = {}
local buffer = require("forge.buffer")

local function file_key(id) return "file:" .. tostring(id) end

local function section(record)
  return record.section == "untracked" and "unstaged" or record.section
end

---@param session ForgeStatusReplica
---@param id string
---@param offset? integer
---@return integer?
function M.physical(session, id, offset)
  if not session.sequence.node[id] then return end
  local _, start = session.sequence:position(id)
  return buffer.physical_row(session, start + (offset or 0))
end

local function coordinate(range, relative)
  if type(range) == "table" then return math.min(range.start + relative, range["end"] - 1) end
end

-- Read only the expanded file containing a tracked position. The tree also
-- contains compact file rows and inline cards that do not belong in the diff.
local function body(session, file, cache)
  if cache[file] then return cache[file] end
  local key = file_key(file)
  local rows = { source = {}, heading = {}, by_row = {}, by_block = {}, fingerprint = {} }
  cache[file] = rows
  if not session.sequence.node[key] then return rows end
  local index, start = session.sequence:position(key)
  start = start + session.sequence.node[key].entry.row_count
  local group = 0
  for i = index + 1, session.sequence:count() - 1 do
    local node = session.sequence:at(i)
    if session.body_owner[node.id] ~= file then break end
    local entry = node.entry
    local metadata = entry.metadata
    local anchor = metadata.source_anchor
    rows.by_block[node.id] = {}
    for offset = 0, entry.row_count - 1 do
      local item = { block = node.id, offset = offset, row = buffer.physical_row(session, start + offset) }
      if entry.hunk_header and entry.hunk_header[offset] then
        group = group + 1
        rows.heading[group], item.header = item, true
      elseif entry.hunk_gap and entry.hunk_gap[offset] then
        item.gap = true
        for _, control in ipairs(metadata.gaps or {}) do
          if control.row == offset then item.control, item.preceding = control.id, #rows.source break end
        end
      elseif type(anchor) == "table" then
        item.before, item.after = coordinate(anchor.before, offset), coordinate(anchor.after, offset)
        local relative = require("forge.node_projection").source_position(session, node.id,
          { row = offset, column = 0 }).row
        item.owner, item.text = anchor.owner, session.source_entry[node.id].text[relative + 1]
        item.index = #rows.source + 1
        rows.source[item.index] = item
        local fingerprint = metadata.diff_question_anchor
        if type(fingerprint) == "string" then
          item.fingerprint = fingerprint
          rows.fingerprint[fingerprint] = rows.fingerprint[fingerprint] == nil and item or false
        end
      end
      item.group = group
      rows.by_row[item.row], rows.by_block[node.id][offset] = item, item
    end
    start = start + entry.row_count
  end
  return rows
end

-- Use unique edit fingerprints and the unchanged side of an index write
-- as boundaries. A repeated line cannot migrate across a verified match.
local function align(old, new, side)
  local matches, replacements, groups = {}, {}, {}
  local stable, coordinates = {}, {}
  for _, item in ipairs(new.source) do
    stable[item.block] = stable[item.block] or {}
    stable[item.block][item.offset] = item
    if side and item[side] then coordinates[item[side]] = item end
  end
  local left, right = 1, 1
  local function text(source, first, limit)
    local result = {}
    for i = first, limit - 1 do result[#result + 1] = source[i].text .. "\n" end
    return table.concat(result)
  end
  local function gap(stop, limit)
    if left == stop or right == limit then return end
    local a, b = left, right
    local function equal_until(last)
      while a < last do
        local x, y = old.source[a], new.source[b]
        if x.before and y.before or x.after and y.after then matches[x] = y end
        a, b = a + 1, b + 1
      end
    end
    local changes = vim.text.diff(text(old.source, left, stop), text(new.source, right, limit),
      { result_type = "indices", algorithm = "histogram" })
    for _, edit in ipairs(changes) do
      local first, removed, next_first, added = unpack(edit)
      first = left + first - (removed == 0 and 0 or 1)
      next_first = right + next_first - (added == 0 and 0 or 1)
      equal_until(first)
      if added > 0 then
        for i = first, first + removed - 1 do replacements[old.source[i]] = new.source[next_first] end
      end
      a, b = first + removed, next_first + added
    end
    equal_until(stop)
  end
  for i, item in ipairs(old.source) do
    local block = stable[item.block]
    local same = block and block[item.offset]
    local exact = same and item.owner == same.owner and same
      or item.fingerprint and old.fingerprint[item.fingerprint] == item and new.fingerprint[item.fingerprint]
      or side and coordinates[item[side]]
    if exact and exact.text == item.text and exact.index >= right then
      gap(i, exact.index)
      matches[item] = exact
      left, right = i + 1, exact.index + 1
    end
  end
  gap(#old.source + 1, #new.source + 1)
  for _, item in ipairs(old.source) do
    local match = matches[item]
    if match and match.group > 0 then groups[item.group] = groups[item.group] or new.heading[match.group] end
  end
  for i, header in ipairs(old.heading) do
    local block = new.by_block[header.block]
    local same = block and block[header.offset]
    if same and same.header and not groups[i] then groups[i] = same end
  end
  return { matches = matches, replacements = replacements, groups = groups }
end

local function neighbors(session, file, direction, removed)
  local key = file_key(file)
  if not session.root.node[key] then return end
  local index = session.root:position(key)
  for i = index + direction, direction == 1 and session.root:count() - 1 or 0, direction do
    local node = session.root:at(i)
    local id = node.entry.file
    if not id then break end
    if not removed[id] then return id end
  end
end

---Move to the next visible file before a marker write returns to the editor.
---@param session ForgeStatusReplica
---@param window integer
---@param id integer
---@param pending table<integer, boolean>
function M.advance_ignore(session, window, id, pending)
  local next_id = neighbors(session, id, 1, pending) or neighbors(session, id, -1, pending)
  local row = next_id and M.physical(session, file_key(next_id))
  if row then vim.api.nvim_win_set_cursor(window, { row + 1, vim.api.nvim_win_get_cursor(window)[2] }) end
end

---Capture one semantic position before replacing the projection.
---@param session ForgeStatusReplica
---@param row integer
---@param cache table
---@return table?
function M.capture(session, row, cache)
  local card = session.status_cards and session.status_cards.rows[row]
  local source = card and card.source or row
  local located = session.decoration_location and session.decoration_location(source)
  if session.decoration_location and not located then return end
  local node = located and session.sequence.node[located.block] or session.sequence:locate(source)
  if not node then return end
  local file = session.body_owner[node.id] or tonumber(node.id:match("^file:(%d+)$"))
  local model = file and session.file[file]
  if not model or model.owner and not (cache.affected and cache.affected[file]) then return end
  local address = { file = file, path = model.record.path, section = section(model.record),
    row = source, card = card, heading = M.physical(session, file_key(file)),
    following = neighbors(session, file, 1, cache.removed), previous = neighbors(session, file, -1, cache.removed) }
  if address.previous then address.previous_row = M.physical(session, file_key(address.previous)) end
  if cache.cards_only or cache.untouched and not cache.affected[file] then
    local _, start = session.sequence:position(node.id)
    address.stable = { block = node.id, offset = located and located.position.row or source - start }
  elseif session.body_owner[node.id] then
    address.body = body(session, file, cache.old)
    address.item = address.body.by_row[source]
    if not address.item or not (address.item.header or address.item.gap or address.item.index) then return end
  end
  return address
end

local function file_heading(session, file)
  local row = file and M.physical(session, file_key(file))
  if not row then return end
  local model = session.file[file]
  local text = vim.api.nvim_buf_get_lines(session.buffer, row, row + 1, false)[1] or ""
  local path = model and (model.display_path or model.record.path)
  local start = path and text:find(path, 1, true) or text:find("…", 1, true)
  return { row = row, column = (start or 1) - 1, file = file }
end

local function missing_file(session, old)
  local heading = file_heading(session, old.following) or file_heading(session, old.previous)
  if heading then return heading end
  for _, name in ipairs({ old.section, old.section == "staged" and "unstaged" or "staged", "conflicted", "ignored" }) do
    local row = M.physical(session, "section:" .. name, 1)
    if row then return { row = row, column = 0 } end
  end
  return { row = 0, column = 0 }
end

---Match the old body once per file even when multiple splits display it.
---@param session ForgeStatusReplica
---@param old table
---@param cache table
---@return table?, table?
function M.match(session, old, cache)
  local file = old.file
  if not file then return nil, missing_file(session, old) end
  local model = session.file[file]
  if not model or section(model.record) ~= old.section or model.record.path ~= old.path then
    file = cache.paths[old.section .. "\0" .. old.path]
    model = file and session.file[file]
  end
  if not model then return nil, missing_file(session, old) end
  local heading = file_heading(session, file)
  if not heading then return nil, missing_file(session, old) end
  if not old.item then return nil, heading end
  if not session.sequence.node[old.item.block] and session.projection.source.sequence.node[old.item.block] then
    local original = session.projection.source.sequence:position(old.item.block)
    local closest
    for _, record in pairs(session.source_fold.record) do
      local owner = record.owner
      if session.sequence.node[owner] then
        local first = session.projection.source.sequence:position(owner)
        local last = session.projection.source.sequence:position(record.fold["end"].block)
        if first and last and first < original and last >= original and (not closest or first > closest) then
          heading, closest = { row = M.physical(session, owner, record.fold.start.row), column = 0 }, first
        end
      end
    end
    return nil, heading
  end
  local new = body(session, file, cache.new)
  if not cache.match[file] then
    local side = cache.index_edit and (old.section == "unstaged" and "after" or "before") or nil
    cache.match[file] = align(old.body, new, side)
  end
  local map = cache.match[file]
  if old.item.gap then
    local block = new.by_block[old.item.block]
    local gap = block and block[old.item.offset]
    local group = map.groups[old.item.group]
    if old.item.control then
      -- A partial reveal moves the same control. Once it disappears the
      -- first newly visible source row takes its place.
      if gap and gap.control == old.item.control then
        map.matches[old.item] = gap
      else
        local before = map.matches[old.body.source[old.item.preceding]]
        local after = map.matches[old.body.source[old.item.preceding + 1]]
        if before and after and before.index + 1 < after.index then
          map.replacements[old.item] = new.source[before.index + 1]
        end
      end
    elseif group then
      map.matches[old.item] = gap and gap.gap and gap.group == group.group and gap or group
    end
  end
  return map, heading
end

---Resolve a removed hunk by its original neighbors, even when ordinals change.
---@param old table
---@param map table
---@param direction integer
---@return table?
function M.adjacent(old, map, direction)
  local group = old.item.group
  for i = group + direction, direction == 1 and #old.body.heading or 1, direction do
    if map.groups[i] and map.groups[i] ~= map.groups[group] then return map.groups[i] end
  end
end

---Find the first surviving source row on one side of a gap.
---@param old table
---@param map table
---@param direction integer
---@param same_group? boolean
---@return table?, table?
function M.survivor(old, map, direction, same_group)
  local item = old.item
  if not item.index then return end
  for i = item.index + direction, direction == 1 and #old.body.source or 1, direction do
    local other = old.body.source[i]
    if same_group and other.group ~= item.group then break end
    if map.matches[other] then return map.matches[other], other end
  end
end

return M
