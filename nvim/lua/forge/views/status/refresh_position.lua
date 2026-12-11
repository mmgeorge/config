local M = {}
local render = require("forge.status_render")
local buffer = require("forge.buffer")

---@class ForgeStatusRefreshPosition
---@field file integer|string
---@field generation? integer
---@field column integer
---@field before? integer
---@field after? integer
---@field text string
---@field source_heading? boolean
---@field heading_column? integer
---@field missing_row? integer

local function anchor_line(range, offset)
  return type(range) == "table" and math.min(range.start + offset, range["end"] - 1) or nil
end

local function heading(replica, file)
  local id = "file:" .. tostring(file)
  if not replica.sequence.node[id] then return nil end
  local _, row = replica.sequence:position(id)
  return buffer.physical_row(replica, row) + 1
end

local function nearest_heading(replica, block, row, removed, include_current)
  local index = replica.sequence:position(block)
  local nearest, distance
  for _, direction in ipairs({ 1, -1 }) do
    local next_index = include_current and index or index + direction
    while next_index >= 0 and next_index < replica.sequence:count() do
      local node = replica.sequence:at(next_index)
      local entry = replica.source_entry[node.id]
      local location = entry and entry.location
      if location and location.kind == "file" and not removed(location.id) then
        local candidate_distance = math.abs(row - heading(replica, location.id))
        if not distance or candidate_distance < distance then
          nearest, distance = location.id, candidate_distance
        end
        break
      end
      next_index = next_index + direction
    end
  end
  return nearest
end

---Capture logical return targets just before the refresh publishes its new inventory.
local function capture(replica, replacement_for, removed, replacements)
  local result = {}
  local current, mode = vim.api.nvim_get_current_win(), vim.fn.mode(1)
  local selecting = mode == "v" or mode == "V" or mode == "\22"
    or mode == "s" or mode == "S" or mode == "\19"
  for _, window in ipairs(vim.fn.win_findbuf(replica.buffer)) do
    if window == current and selecting then goto continue end
    local cursor = vim.api.nvim_win_get_cursor(window)
    local location = render.locate(replica, cursor[1] - 1, cursor[2])
    if not location or not location.location then goto continue end
    local target = location.location
    local file = target.kind == "file" and target.id or target.kind == "body" and target.file
    if file then
      local model = replica.file[file]
      local replacement = replacement_for(file)
      if removed(file) then
        for _, candidate in ipairs(replacements) do
          if candidate.path == model.record.path then replacement = candidate break end
        end
      end
      if replacement and (replacement.id ~= file or replacement.generation ~= model.record.generation) then
        local entry = target.kind == "body" and replica.source_entry[location.block]
        local anchor = entry and entry.metadata.source_anchor
        result[window] = { file = replacement.id, generation = replacement.generation, column = cursor[2],
          before = type(anchor) == "table" and anchor_line(anchor.before, location.position.row) or nil,
          after = type(anchor) == "table" and anchor_line(anchor.after, location.position.row) or nil,
          text = entry and entry.text[location.position.row + 1] or "",
          source_heading = entry and #(entry.metadata.fold or {}) > 0 or false }
      elseif removed(file) then
        local nearest = nearest_heading(replica, location.block, cursor[1], removed)
        result[window] = { file = nearest or file, missing_row = cursor[1], column = 0, text = "" }
      end
    end
    ::continue::
  end
  return result
end

function M.capture_delta(replica, delta)
  local changed, removed = {}, {}
  for _, file in ipairs(delta.file) do changed[file.id] = file end
  for _, id in ipairs(delta.removed) do removed[id] = true end
  return capture(replica, function(id) return changed[id] end, function(id) return removed[id] end, delta.file)
end

function M.capture_snapshot(replica, file, records)
  return capture(replica, function(id) return file[id] and file[id].record end,
    function(id) return file[id] == nil end, records)
end

---Land on the surviving heading now and defer only the source identity until demand delivers it.
function M.land(replica, positions)
  for window, position in pairs(positions) do
    local row = heading(replica, position.file)
    if not row and position.missing_row and replica.sequence:count() > 0 then
      local start = math.min(position.missing_row - 1, replica.row_count - 1)
      local node = replica.sequence:locate(start)
      local file = node and nearest_heading(replica, node.id, start + 1, function() return false end, true)
      if file then row = heading(replica, file) end
    end
    if row then
      vim.api.nvim_win_set_cursor(window, { row, position.column })
      position.heading_column = vim.api.nvim_win_get_cursor(window)[2]
    end
    if not row or not (position.before or position.after) then positions[window] = nil end
  end
end

function M.current(replica, window, position)
  if not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= replica.buffer then return false end
  local model = replica.file[position.file]
  if not model or model.record.generation ~= position.generation then return false end
  local cursor = vim.api.nvim_win_get_cursor(window)
  return heading(replica, position.file) == cursor[1] and position.heading_column == cursor[2]
end

function M.prune(replica, positions)
  for window, position in pairs(positions or {}) do
    if not M.current(replica, window, position) then positions[window] = nil end
  end
end

local function closer(score, previous)
  if not previous then return true end
  for index, value in ipairs(score) do
    if value ~= previous[index] then return value < previous[index] end
  end
  return false
end

local function nearest_source(replica, model, position)
  local best, best_score
  for index = 0, model.body.sequence:count() - 1 do
    local node = model.body.sequence:at(index)
    local anchor = node.entry.metadata.source_anchor
    if replica.sequence.node[node.id] and type(anchor) == "table" then
      local _, row = replica.sequence:position(node.id)
      for _, side in ipairs({ "after", "before" }) do
        local line, range = position[side], anchor[side]
        if line and type(range) == "table" then
          local offset = math.min(math.max(0, line - range.start), node.entry.row_count - 1)
          -- Prefer like-for-like display rows and unchanged text before falling back to coordinates.
          local score = {
            (#(node.entry.metadata.fold or {}) > 0) == position.source_heading and 0 or 1,
            node.entry.text[offset + 1] == position.text and 0 or 1,
            math.max(range.start - line, line - range["end"] + 1, 0),
            range["end"] - range.start,
          }
          if closer(score, best_score) then
            best, best_score = row + offset, score
          end
        end
      end
    end
  end
  return best
end

function M.deliver(replica, positions, file, generation)
  local model = replica.file[file]
  for window, position in pairs(positions or {}) do
    if position.file == file and position.generation == generation then
      positions[window] = nil
      if model and model.body and M.current(replica, window, position) then
        local row = nearest_source(replica, model, position)
        if row then vim.api.nvim_win_set_cursor(window, { buffer.physical_row(replica, row) + 1, position.column }) end
      end
    end
  end
end

return M
