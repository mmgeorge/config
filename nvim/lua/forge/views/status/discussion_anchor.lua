-- A saved range belongs to the opening file. Cache translations by file
-- generation, independently of paging, folding and the current window.
local rpc = require("forge.rpc")
local client = require("forge.client")
local selection = require("forge.shared.diff_selection")
local M = {}

local function source(replica, scope, file, generation, side)
  return { document = replica.document, file = file, generation = generation, side = side,
    base = scope.base, checkout = scope.checkout, data_root = vim.fs.joinpath(vim.fn.stdpath("data"), "forge", "harness") }
end

---@param replica ForgeStatusReplica
---@param anchor ForgeStatusQuestionAnchor
---@param done fun(failure?: string)
function M.capture(replica, anchor, done)
  if anchor.snapshot then done() return end
  local side = anchor.before and not anchor.after and "old" or "new"
  local address = source(replica, anchor.scope, anchor.file, anchor.generation, side)
  rpc.repository_status_document({ operation = "capture_discussion", source = address }, function(result, failure)
    if failure or not result or not result.blob then
      done(failure or "Could not capture the reviewed file")
      return
    end
    anchor.snapshot = { blob = result.blob, side = result.side, line_range = anchor.line_range }
    done()
  end)
end

local function group_for(owner, anchor)
  local snapshot = anchor.snapshot
  local range = snapshot and snapshot.line_range
  if not range then return end
  local key = snapshot.blob .. ":" .. snapshot.side
  local group = owner.groups[key]
  if not group then
    group = { snapshot = snapshot, scope = anchor.scope, results = {} }
    owner.groups[key] = group
  end
  local id = range[1] .. ":" .. range[2]
  return group, id
end

-- Gather opening ranges for one file generation before requesting any comparisons.
local function collect(owner, anchor, batches)
  local group, id = group_for(owner, anchor)
  if not group then return end
  if group.results[id] ~= nil then return group.results[id] end
  batches = batches or {}
  local batch = batches[group]
  if not batch then
    batch = { ids = {}, ranges = {} }
    batches[group] = batch
  end
  batch.ids[#batch.ids + 1] = id
  batch.ranges[#batch.ranges + 1] = anchor.snapshot.line_range
  group.results[id] = false
  return false, batches
end

local function compare(replica, owner, group, batch, valid, done)
  local snapshot = group.snapshot
  local address = source(replica, group.scope, owner.file, owner.generation, snapshot.side)
  rpc.repository_status_document({ operation = "map_discussion", source = address,
    blob = snapshot.blob, ranges = batch.ranges }, function(result, failure)
    if not valid() then done(false) return end
    if failure or type(result) ~= "table" or type(result.ranges) ~= "table"
      or #result.ranges ~= #batch.ids then
      -- A transient failure must not permanently poison this generation.
      for _, id in ipairs(batch.ids) do group.results[id] = nil end
      require("forge.infra.notifications").warn(failure or "Missing discussion placement", "Forge discussion")
      done(false)
      return
    end
    for i, id in ipairs(batch.ids) do
      local range = result.ranges[i]
      group.results[id] = { side = result.side, unchanged = result.unchanged,
        range = type(range) == "table" and range or nil }
    end
    done(true)
  end)
end

---@class ForgeStatusPlacement
---@field side "old"|"new"
---@field range? integer[]
---@field unchanged boolean

---@param replica ForgeStatusReplica
---@param current fun(scope: ForgeStatusDiscussionScope):boolean
---@param redraw fun()
function M.attach(replica, current, redraw)
  local live, prepared = {}, {}
  local mapping = {}

  function mapping.reset()
    live, prepared = {}, {}
  end

  function mapping.retire_files()
    for file in pairs(live) do
      if not replica.file[file] then live[file] = nil end
    end
  end

  function mapping.remember(anchor)
    local snapshot = anchor.snapshot
    if not snapshot.line_range then return end
    local model = replica.file[anchor.file]
    if not model or model.record.generation ~= anchor.generation then return end
    local owner = live[anchor.file]
    if not owner or owner.generation ~= anchor.generation then
      owner = { file = anchor.file, generation = anchor.generation, groups = {} }
      live[anchor.file] = owner
    end
    local group, id = group_for(owner, anchor)
    group.results[id] = { range = snapshot.line_range, side = snapshot.side, unchanged = true }
  end

  -- Complete visible replacements before publishing the new body. Neither
  -- this callback nor a late response may repaint the preceding generation.
  function mapping.prepare(record, anchors, ready)
    local file = record.id
    local owner = { file = file, generation = record.generation, groups = {} }
    local batches = {}
    for _, anchor in ipairs(anchors) do collect(owner, anchor, batches) end
    local remaining = vim.tbl_count(batches)
    if remaining == 0 then ready() return end
    prepared[file] = owner
    local host = client.host_get_generation()
    for group, batch in pairs(batches) do
      compare(replica, owner, group, batch, function()
        return current(group.scope) and host == client.host_get_generation() and prepared[file] == owner
      end, function()
        remaining = remaining - 1
        if remaining == 0 then ready() end
      end)
    end
  end

  function mapping.prepared(file, anchor)
    if not prepared[file] then return end
    local group, id = group_for(prepared[file], anchor)
    return group and group.results[id]
  end

  ---@return ForgeStatusPlacement|false|nil False while waiting, nil for a legacy anchor.
  function mapping.resolve(model, anchor)
    if not anchor.snapshot or not anchor.snapshot.line_range then return end
    local file, generation = model.record.id, model.record.generation
    local owner = live[file]
    if not owner or owner.generation ~= generation then
      local candidate = prepared[file]
      if candidate and candidate.generation == generation then
        owner, prepared[file] = candidate, nil
      else
        owner = { file = file, generation = generation, groups = {} }
      end
      live[file] = owner
    end
    local result, batches = collect(owner, anchor, owner.batches)
    if batches and not owner.batches then
      owner.batches = batches
      local host = client.host_get_generation()
      local function valid()
        local file_model = replica.file and replica.file[file]
        return current(anchor.scope) and host == client.host_get_generation() and file_model
          and file_model.record.generation == generation and live[file] == owner
      end
      vim.schedule(function()
        owner.batches = nil
        if not valid() then return end
        for group, batch in pairs(batches) do
          compare(replica, owner, group, batch, valid, function(changed)
            if changed then redraw() end
          end)
        end
      end)
    end
    return result
  end

  return mapping
end

-- Index source coordinates only. Folds and card redraws change the projection
-- independently of the loaded body and never participate in source matching.
---@param model ForgeStatusFileModel
function M.rows(model)
  local rows = {}
  for block, entry in pairs(model.body.block) do
    for offset, text in ipairs(entry.text) do
      local before, after = selection.coordinates(entry.metadata, offset - 1)
      local control = entry.hunk_header and entry.hunk_header[offset - 1]
        or entry.hunk_gap and entry.hunk_gap[offset - 1]
      if not control and (before or after) then
        rows[#rows + 1] = { block = block, offset = offset - 1, text = text, before = before, after = after,
          fingerprint = offset == 1 and entry.metadata.diff_question_anchor or nil }
      end
    end
  end
  return rows
end

---@param anchor ForgeStatusQuestionAnchor
---@param placement? ForgeStatusPlacement
---@param original_text? string
---@param partial? boolean
function M.nearest(rows, anchor, placement, original_text, partial)
  if placement and not placement.range then return end
  local range = placement and placement.range or anchor.line_range
  local side = placement and placement.side or (anchor.fingerprint:find(":old:", 1, true) and "old" or "new")
  local target = range and range[2] - 1
  local best
  for _, item in ipairs(rows) do
    local line = side == "old" and item.before or nil
    if side == "new" then line = item.after end
    local opposite = line == nil
    line = line or item.after or item.before
    local exact = item.fingerprint == anchor.fingerprint and (not placement or line == target)
    local same = original_text ~= nil and item.text == original_text
    local at_target = not opposite and line == target
    local fallback = not partial and not (placement and placement.unchanged)
    if at_target or not placement and exact or fallback and (target or same) then
      local distance = target and math.abs(line - target) or 0
      local rank = placement and placement.unchanged and 5 or opposite and -1
        or exact and 4 or placement and 3 or same and 2 or 0
      if not best or rank > best.rank or rank == best.rank and (distance < best.distance
        or distance == best.distance and line > best.line) then
        best = { block = item.block, offset = item.offset, line = line, distance = distance, rank = rank,
          text = item.text, range = placement and placement.range, unchanged = placement and placement.unchanged,
          exact = exact, at_target = at_target }
      end
    end
  end
  -- The checkpoint still identifies the file when a filter or page boundary
  -- omits its line. Keep that match ahead of edits in the other Git section.
  if not best and placement and placement.unchanged then
    return { unchanged = true, rank = 5, distance = 0, line = target, range = range }
  end
  return best
end

return M
