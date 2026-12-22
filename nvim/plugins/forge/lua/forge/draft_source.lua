local M = {}

---@class ForgeDraftSourceIdentity: ForgeDraftSourceRow
---@field block string
---@field position {row: integer, column: integer}
---@field canonical_row? integer
---@field target? string
---@field metadata? table

---@param replica table
---@param comments ForgeDraftCommentState
---@param current_source fun(): ForgeDraftSourceIdentity[]
function M.attach(replica, comments, current_source)
  local tick, generation
  local by_row, by_canonical, position = {}, {}, {}
  local last_canonical = 0
  replica.prepare_source = function()
    local current_tick = vim.api.nvim_buf_get_changedtick(comments.buf)
    if tick == current_tick and generation == comments.generation then return end
    local source = current_source()
    last_canonical = replica.row_count - 1
    for index, original in ipairs(source) do
      last_canonical = math.max(last_canonical, original.canonical_row or index - 1)
    end
    local source_index = {}
    for _, mark in ipairs(comments.source_mark) do source_index[mark.mark] = mark.source_index end
    by_row, by_canonical, position = {}, {}, {}
    for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(comments.buf, comments.namespace, 0, -1, {})) do
      local index = source_index[mark[1]]
      if index then
        local original = source[index]
        local canonical = original.canonical_row or index - 1
        by_row[mark[2]] = original
        by_canonical[canonical] = by_canonical[canonical] or mark[2]
        position[#position + 1] = { row = mark[2], canonical = canonical, source = original }
      end
    end
    tick, generation = current_tick, comments.generation
  end
  local function preceding(row)
    replica.prepare_source()
    local low, high, selected = 1, #position, nil
    while low <= high do
      local middle = math.floor((low + high) / 2)
      if position[middle].row <= row then selected, low = position[middle], middle + 1
      else high = middle - 1 end
    end
    return selected
  end
  replica.decoration_location = function(row)
    replica.prepare_source()
    return by_row[row]
  end
  replica.preview_gutter = function(row)
    local mapped = comments.preview_row and comments.preview_row[row]
    return mapped and mapped.gutter
  end
  replica.locate = function(row, column)
    local selected = preceding(row)
    if not selected then return nil end
    local original = selected.source
    -- Annotation columns belong to the draft text, not to its preceding source line.
    local source_column = selected.row == row and math.max(0, column - (original.display_indent or 0))
      or original.position.column
    source_column = math.min(source_column, #original.text)
    while source_column > 0 and (original.text:byte(source_column + 1) or 0) >= 0x80
      and (original.text:byte(source_column + 1) or 0) < 0xC0 do source_column = source_column - 1 end
    local position = { row = original.position.row, column = source_column }
    local targets = original.metadata and original.metadata.target
    local target
    if type(targets) == "table" then target = require("forge.buffer").target_at(targets, position)
    else target = original.target ~= vim.NIL and original.target or nil end
    return { block = original.block, position = position, target = target }
  end
  replica.physical_row = function(row)
    replica.prepare_source()
    if row > last_canonical then return vim.api.nvim_buf_line_count(comments.buf) end
    if by_canonical[row] then return by_canonical[row] end
    local low, high, following = 1, #position, nil
    while low <= high do
      local middle = math.floor((low + high) / 2)
      if position[middle].canonical > row then following, high = position[middle].row, middle - 1
      else low = middle + 1 end
    end
    return following or vim.api.nvim_buf_line_count(comments.buf)
  end
  replica.physical_column = function(row, column)
    replica.prepare_source()
    local physical = by_canonical[row]
    local original = physical and by_row[physical]
    return column + (original and original.display_indent or 0)
  end
  local after_render = comments.after_render
  replica.source_layout_row = function(row)
    replica.prepare_source()
    return by_canonical[row]
  end
  local function refresh_layout()
    replica.prepare_source()
    require("forge.buffer").refresh_source_layout(replica, replica.source_layout_row)
  end
  comments.after_render = function(...)
    if after_render then after_render(...) end
    refresh_layout()
  end
  refresh_layout()
end

return M
