local M = {}
local kinds = { "unstaged", "staged", "conflicted", "ignored" }
local fields = { "pending", "diff_view", "head", "context" }
local function key(id) return "file:" .. string.format("%.0f", id) end
local function group(kind) return kind == "untracked" and "unstaged" or kind end

---Resolve moves from this step's base, never from a later queued revision.
---@param delta table
---@param lookup fun(id: integer): ForgeStatusFileRecord?
---@return table
function M.expand_moves(delta, lookup)
  if not delta.moved or #delta.moved == 0 then return delta end
  local removed, seen, files = {}, {}, {}
  for _, id in ipairs(delta.removed) do removed[id] = true end
  for _, file in ipairs(delta.file) do files[#files + 1], seen[file.id] = file, true end
  for _, move in ipairs(delta.moved) do
    local old, id, section = move[1], move[2], move[3]
    local before = assert(lookup(old), "missing base file for section move")
    assert(removed[old] and not removed[id] and not seen[id] and not lookup(id)
      and ((section == "staged" and group(before.section) == "unstaged")
        or (before.section == "staged" and group(section) == "unstaged")), "invalid file move")
    removed[old], seen[id] = nil, true
    local untracked, header = section == "untracked", before.header
    -- Only the trailing unknown-count marker changes for new files crossing the index.
    if untracked ~= before.untracked and before.stats.state == "unknown" then
      assert(before.change == "added", "unexpected moved file kind")
      header = { header[1], header[2] }
      if untracked then header[3] = { text = " new", capture = "ForgeStatusPath" } end
    end
    files[#files + 1] = { id = id, generation = 1, section = section, untracked = untracked,
      path = before.path, change = before.change, origin = before.origin, stats = before.stats, header = header }
  end
  return vim.tbl_extend("force", delta, { file = files, moved = {} })
end

-- Logical root positions count headers, not the physical rows in expanded bodies.
function M.groups(session)
  local result = {}
  local limit = session.root:count() - session.presentation_regions.tail_count
  for i = #kinds, 1, -1 do
    local kind = kinds[i]
    local id = "section:" .. kind
    if session.root.node[id] then
      local first = session.root:position(id) + 1
      result[kind] = { first = first, count = limit - first }
      limit = first - 1
    end
  end
  return result
end

function M.rank(session, id)
  local position = session.root:position(key(id))
  local rank = position - session.presentation_regions.prefix_count + 1
  for _, kind in ipairs(kinds) do
    local heading = "section:" .. kind
    if session.root.node[heading] and session.root:position(heading) < position then rank = rank - 1 end
  end
  return rank
end

function M.page(session, first, last)
  local groups, page, rank = M.groups(session), {}, 1
  for _, kind in ipairs(kinds) do
    local g = groups[kind]
    if g then
      for i = math.max(0, first - rank), math.min(g.count - 1, last - rank) do
        page[#page + 1] = session.file[session.root:at(g.first + i).entry.file]
      end
      rank = rank + g.count
    end
  end
  return page
end

---Flatten only for callers explicitly requesting the full semantic snapshot.
function M.snapshot(session, fields)
  return setmetatable(fields, { __index = function(snapshot, name)
    if name ~= "file" and name ~= "section" then return nil end
    local file, section, groups = {}, {}, M.groups(session)
    for _, kind in ipairs(kinds) do
      local g = groups[kind]
      if g then
        local ids = {}
        for i = 0, g.count - 1 do
          local id = session.root:at(g.first + i).entry.file
          file[#file + 1], ids[i + 1] = session.file[id].record, id
        end
        section[#section + 1] = { kind = kind, file = ids }
      end
    end
    snapshot.file, snapshot.section = file, section
    return snapshot[name]
  end })
end

local function validate_revision(delta, document, base, next_revision)
  assert(delta.document == document and delta.base == base and delta.next == next_revision
    and delta.next <= 9007199254740991, "status delta revision differs")
end

---Resolve a single revision against its own source records.
---@param document string
---@param revision integer
---@param delta table
---@param lookup fun(id: integer): ForgeStatusFileRecord?
---@return table
function M.step(document, revision, delta, lookup)
  validate_revision(delta, document, revision, revision + 1)
  return M.expand_moves(delta, lookup)
end

local function section_changes(delta)
  local replacement, edits = {}, {}
  for _, section in ipairs(delta.section or {}) do
    assert(not replacement[section.kind], "duplicate section replacement")
    replacement[section.kind] = section.file
  end
  for _, edit in ipairs(delta.section_edit or {}) do
    assert(not replacement[edit.kind], "overlapping section replacement")
    local list = edits[edit.kind] or {}
    local previous = list[#list]
    local consumed = previous and previous.start + previous.removed or 0
    assert(edit.start % 1 == 0 and edit.removed % 1 == 0 and edit.start >= consumed and edit.removed >= 0,
      "invalid section splice")
    list[#list + 1], edits[edit.kind] = edit, list
  end
  return replacement, edits
end

-- Each edit uses positions in the same base section. Copy each retained run once.
local function apply_sections(delta, membership, members)
  local replacement, edits = section_changes(delta)
  for kind, ids in pairs(replacement) do membership[kind] = ids end
  for kind, list in pairs(edits) do
    local ids = membership[kind] or members(kind)
    local next_ids, consumed = {}, 0
    for _, edit in ipairs(list) do
      assert(edit.start + edit.removed <= #ids, "invalid section splice")
      vim.list_extend(next_ids, ids, consumed + 1, edit.start)
      vim.list_extend(next_ids, edit.file)
      consumed = edit.start + edit.removed
    end
    vim.list_extend(next_ids, ids, consumed + 1)
    membership[kind] = next_ids
  end
end

---Update a complete inventory for filtered views and historical comparisons.
---@param previous table
---@param delta table
---@return table, table<integer, ForgeStatusFileRecord>
function M.apply_delta(previous, delta)
  local record, membership = {}, {}
  for _, file in ipairs(previous.file) do record[file.id] = file end
  for _, section in ipairs(previous.section) do membership[section.kind] = section.file end
  delta = M.step(previous.document, previous.revision, delta, function(id) return record[id] end)
  for _, id in ipairs(delta.removed) do record[id] = nil end
  for _, file in ipairs(delta.file) do record[file.id] = file end
  apply_sections(delta, membership, function() return {} end)
  local snapshot = vim.tbl_extend("force", previous, { revision = delta.next, file = {}, section = {} })
  for _, name in ipairs(fields) do snapshot[name] = delta[name] or previous[name] end
  for _, kind in ipairs(kinds) do
    local ids = membership[kind]
    if ids and #ids > 0 then
      snapshot.section[#snapshot.section + 1] = { kind = kind, file = ids }
      for _, id in ipairs(ids) do
        snapshot.file[#snapshot.file + 1] = assert(record[id], "delta section has missing file")
      end
    end
    membership[kind] = nil
  end
  assert(not next(membership), "unknown status section")
  return snapshot, record
end

-- Represent each consecutive run of unchanged files by its final file. The
-- renderer uses its actual fold endpoint while the splice skips the entire run.
function M.plan(session, delta, bodies, validated_revision)
  local previous = session.inventory
  validate_revision(delta, session.document, previous.revision, validated_revision or previous.revision + 1)
  local next_fields = {}
  for name, value in pairs(previous) do
    if name ~= "file" and name ~= "section" then next_fields[name] = value end
  end
  next_fields.revision = delta.next
  for _, name in ipairs(fields) do
    if delta[name] then next_fields[name] = delta[name] end
  end
  local mini = vim.tbl_extend("force", next_fields, { file = {}, section = {} })
  local old, changed, removed = M.groups(session), {}, {}
  for _, id in ipairs(delta.removed) do
    assert(session.file[id] and not removed[id], "unknown or duplicate removed file")
    removed[id] = true
  end
  local confirmed = {}
  for _, file in ipairs(delta.file) do
    local id = file.id
    assert(not removed[id] and not changed[id] and not confirmed[id], "conflicting file delta")
    local model = session.file[id]
    local before = model and model.record
    if model and not bodies[id]
      and (before.generation == file.generation or not model.body and not model.recovering)
      and before.section == file.section and before.path == file.path
      and before.change == file.change and before.origin == file.origin and before.untracked == file.untracked
      and type(file.generation) == "number" and file.generation >= before.generation
      and file.generation % 1 == 0 and file.generation <= 9007199254740991
      and vim.deep_equal(before.header, file.header) and vim.deep_equal(before.stats, file.stats) then
      confirmed[id] = file
    else
      changed[id] = file
    end
  end
  for id in pairs(bodies) do
    changed[id] = changed[id] or assert(session.file[id], "status update body has no file").record
  end
  local replacement, edits = section_changes(delta)
  local bands, totals, seen, detached, attached = {}, {}, {}, {}, {}
  for _, kind in ipairs(kinds) do
    local g = old[kind] or { count = 0, first = 0 }
    local ids, changes = {}, {}
    local function at(i) return session.root:at(g.first + i).entry.file end
    local function index(id)
      local model = session.file[id]
      if model and group(model.record.section) == kind then return session.root:position(key(id)) - g.first end
    end
    local total = 0
    local function add(id)
      local record = changed[id] or assert(session.file[id], "missing file in section").record
      assert(not removed[id] and not seen[id] and group(record.section) == kind, "invalid section membership")
      seen[id] = true
      mini.file[#mini.file + 1], ids[#ids + 1] = record, id
      total = total + 1
    end
    local function keep(start, count)
      if count <= 0 then return end
      local id = at(start + count - 1)
      add(id)
      bands[#bands + 1] = { first = key(at(start)), last = key(id) }
      total = total + count - 1
    end
    local replaced = replacement[kind]
    if replaced then
      local start, count, last = 0, 0, -1
      for _, id in ipairs(replaced) do
        assert(not attached[id], "duplicate section member")
        attached[id] = true
        local pos = index(id)
        if not changed[id] and pos and pos > last then
          if count > 0 and pos ~= start + count then keep(start, count) count = 0 end
          if count == 0 then start = pos end
          count, last = count + 1, pos
        else
          keep(start, count)
          count = 0
          add(id)
        end
      end
      keep(start, count)
      for i = 0, g.count - 1 do detached[at(i)] = true end
      replacement[kind] = nil
    else
      local list = edits[kind] or {}
      local consumed = 0
      for id in pairs(changed) do
        local pos = index(id)
        if pos then changes[#changes + 1] = pos end
      end
      table.sort(changes)
      local change = 1
      local function retain_until(finish)
        while changes[change] and changes[change] < finish do
          local pos = changes[change]
          if pos >= consumed then keep(consumed, pos - consumed) add(at(pos)) consumed = pos + 1 end
          change = change + 1
        end
        keep(consumed, finish - consumed)
        consumed = finish
      end
      for _, edit in ipairs(list) do
        assert(edit.start + edit.removed <= g.count, "invalid section splice")
        retain_until(edit.start)
        consumed = edit.start + edit.removed
        for i = edit.start, consumed - 1 do detached[at(i)] = true end
        for _, id in ipairs(edit.file) do
          assert(not attached[id], "duplicate section member")
          attached[id] = true
          add(id)
        end
      end
      retain_until(g.count)
      edits[kind] = nil
    end
    if #ids > 0 then mini.section[#mini.section + 1] = { kind = kind, file = ids } end
    totals[kind] = total
  end
  assert(not next(replacement) and not next(edits), "unknown status section")
  for id in pairs(changed) do assert(seen[id], "changed file has no section") end
  for id in pairs(removed) do assert(detached[id] and not attached[id], "removed file retained by section") end
  for id in pairs(detached) do assert(removed[id] or attached[id], "section dropped a live file") end
  for id in pairs(attached) do assert(not session.file[id] or detached[id], "duplicate live file in section") end
  return { mini = mini, fields = next_fields, bands = bands, totals = totals, removed = removed, changed = changed,
    confirmed = confirmed }
end

---Adopt source identities only after validation, without replacing identical file headings.
function M.confirm(session, confirmed)
  for id, record in pairs(confirmed) do
    local model = session.file[id]
    if model.record.generation ~= record.generation then
      model.count, model.count_retry_epoch, model.region = nil, nil, nil
    end
    model.record = record
    if model.header.compact then model.header.record = record end
  end
end

-- Queued controls can advance several revisions before a single redraw. Only
-- materialize membership for sections actually edited by that batch.
function M.combine(session, updates, close_moved_headings)
  local base = session.inventory.revision
  local delta = { document = session.document, base = base, next = base, removed = {}, file = {}, section = {} }
  local record, retired, membership = {}, {}, {}
  local groups = M.groups(session)
  local function members(kind)
    local old, ids = groups[kind], {}
    for i = 0, old and old.count - 1 or -1 do ids[#ids + 1] = session.root:at(old.first + i).entry.file end
    return ids
  end
  for _, update in ipairs(updates) do
    local step = update.delta
    assert(step.document == session.document, "status update identity differs")
    if step.next > delta.next then
      step = M.step(session.document, delta.next, step, function(id)
        if not retired[id] then return record[id] or (session.file[id] and session.file[id].record) end
      end)
      close_moved_headings(session, update)
      delta.next = step.next
      local touched = {}
      for _, id in ipairs(step.removed) do
        assert(not retired[id] and (record[id] or session.file[id]), "unknown or duplicate removed file")
        retired[id], record[id], touched[id] = true, nil, true
      end
      for _, value in ipairs(step.file) do
        assert(not touched[value.id] and not retired[value.id], "conflicting file delta")
        touched[value.id], record[value.id] = true, value
      end
      apply_sections(step, membership, members)
      for _, name in ipairs(fields) do
        if step[name] then delta[name] = step[name] end
      end
    end
  end
  for id in pairs(retired) do if session.file[id] then delta.removed[#delta.removed + 1] = id end end
  for _, value in pairs(record) do delta.file[#delta.file + 1] = value end
  for kind, ids in pairs(membership) do delta.section[#delta.section + 1] = { kind = kind, file = ids } end
  return delta
end

return M
