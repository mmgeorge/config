-- Saved coordinates always refer to the opening file. Only the placement
-- cache changes when the worktree, index, or visible diff changes.
local rpc = require("forge.rpc")
local client = require("forge.client")
local selection = require("forge.shared.diff_selection")
local M = {}

local function source(replica, scope, file, generation, side)
  return { document = replica.document, file = file, generation = generation, side = side,
    base = scope.base, data_root = vim.fs.joinpath(vim.fn.stdpath("data"), "forge", "harness") }
end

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

-- Batch all ranges referring to the same snapshot and current source. A
-- delayed result cannot move a card into a replacement file generation.
function M.attach(replica, current, redraw)
  local cache = {}
  local function mapped(file, model, anchor)
    local snapshot = anchor.snapshot
    local range = snapshot and snapshot.line_range
    if not range then return end
    local generation = model.record.generation
    local owner = cache[file]
    if not owner or owner.generation ~= generation then
      owner = { generation = generation, groups = {} }
      cache[file] = owner
    end
    local group_key = snapshot.blob .. ":" .. snapshot.side
    local group = owner.groups[group_key]
    if not group then
      group = { result = {} }
      owner.groups[group_key] = group
    end
    local key = range[1] .. ":" .. range[2]
    if group.result[key] ~= nil then return group.result[key] end
    group.result[key] = false
    if not group.batch then
      local batch = { keys = {}, ranges = {} }
      group.batch = batch
      local host = client.host_get_generation()
      local function valid()
        local live = replica.file and replica.file[file]
        return current(anchor.scope) and host == client.host_get_generation() and live
          and live.record.generation == generation and cache[file] == owner
      end
      vim.schedule(function()
        group.batch = nil
        if not valid() then return end
        local address = source(replica, anchor.scope, file, generation, snapshot.side)
        rpc.repository_status_document({ operation = "map_discussion", source = address,
          blob = snapshot.blob, ranges = batch.ranges }, function(result, failure)
          if not valid() then return end
          if failure or not result then
            require("forge.infra.notifications").warn(failure or "Missing discussion placement", "Forge discussion")
            return
          end
          for i, id in ipairs(batch.keys) do
            local translated = result.ranges[i]
            if type(translated) == "table" then
              group.result[id] = { range = translated, side = result.side }
            end
          end
          redraw()
        end)
      end)
    end
    local batch = group.batch
    batch.keys[#batch.keys + 1] = key
    batch.ranges[#batch.ranges + 1] = range
  end

  local function reset()
    cache = {}
  end

  return mapped, reset
end

-- Use source coordinates, never screen distance. Headers, controls, and
-- folded rows have no eligible location. Prefer the following line on ties.
function M.rows(model, projected_row)
  local rows = {}
  for block, entry in pairs(model.body.block) do
    for offset, text in ipairs(entry.text) do
      local before, after = selection.coordinates(entry.metadata, offset - 1)
      local control = entry.hunk_header and entry.hunk_header[offset - 1]
        or entry.hunk_gap and entry.hunk_gap[offset - 1]
      if not control and (before or after) then
        local row = projected_row(block, offset - 1)
        if row then
          rows[#rows + 1] = { row = row, text = text, before = before, after = after,
            fingerprint = offset == 1 and entry.metadata.diff_question_anchor or nil }
        end
      end
    end
  end
  return rows
end

function M.nearest(rows, anchor, placement, original_text)
  local range = placement and placement.range or anchor.line_range
  local side = placement and placement.side or anchor.snapshot and anchor.snapshot.side
    or (anchor.fingerprint:find(":old:", 1, true) and "old" or "new")
  local target = range and range[2] - 1
  local best
  for _, item in ipairs(rows) do
    local line = side == "old" and item.before or nil
    if side == "new" then line = item.after end
    local opposite = line == nil
    line = line or item.after or item.before
    local exact = item.fingerprint == anchor.fingerprint and (not placement or line == target)
    local same = original_text ~= nil and item.text == original_text
    if line ~= nil and (target or exact or same) then
      local distance = target and math.abs(line - target) or 0
      local rank = opposite and -1 or exact and 4 or placement and 3 or same and 2 or 0
      if not best or rank > best.rank or rank == best.rank and (distance < best.distance
        or distance == best.distance and line > best.line) then
        best = { row = item.row, line = line, distance = distance, rank = rank, text = item.text,
          range = placement and placement.range, exact = exact }
      end
    end
  end
  return best
end

return M
