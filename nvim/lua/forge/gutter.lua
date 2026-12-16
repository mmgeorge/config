local M = {}
local blank_keys = vim.api.nvim_create_namespace("forge.diff.blank_cursor")
---@type {session: table, window: integer, virtualedit: string}?
local blank_cursor

---@param session table
---@param row integer One-based buffer row.
---@return ForgeRowLayout?
---@return boolean? excluded Presentation row skipped by ordinary selections.
---@return boolean? omitted
---@return table? removals
function M.bounds(session, row)
  local location = session.decoration_location and session.decoration_location(row - 1)
  if session.decoration_location and not location then return nil end
  local node = location and session.sequence.node[location.block] or session.sequence:locate(row - 1)
  if not node then return nil end
  local _, start = session.sequence:position(node.id)
  local relative = location and location.position.row or row - 1 - start
  local omitted = node.entry.hunk_gap and node.entry.hunk_gap[relative]
  return node.entry.row_layout and node.entry.row_layout[relative],
    omitted or node.entry.hunk_header and node.entry.hunk_header[relative], omitted,
    node.entry.metadata.inline_removals and node.entry.metadata.inline_removals[relative]
end

---Byte offset of the source when the gutter covers real padding.
---@param session table
---@param bounds ForgeRowLayout
---@return integer
function M.padding(session, bounds)
  if session.materialized_prefix or bounds.insertion[1].overlay then return bounds.column + bounds.width end
  return 0
end

local function adjacent_row(session, row, step)
  local count = vim.api.nvim_buf_line_count(session.buffer)
  repeat
    row = row + step
    if row < 1 or row > count then return end
    local folded = vim.fn.foldclosed(row)
    if folded >= 0 then row = folded end
    local _, header = M.bounds(session, row)
    if not header then return row end
    if step > 0 and folded >= 0 then row = vim.fn.foldclosedend(row) end
  until false
end

---Restore real EOL before a motion or operator sees the virtual cursor.
---@param session table
function M.release_blank(session)
  local saved = blank_cursor
  if not saved or saved.session ~= session then return end
  blank_cursor = nil
  vim.on_key(nil, blank_keys)
  if vim.api.nvim_win_is_valid(saved.window) then
    local position = saved.window == vim.api.nvim_get_current_win() and vim.fn.getcurpos()
    vim.wo[saved.window].virtualedit = saved.virtualedit
    if position then vim.fn.cursor({ position[2], position[3], 0, position[5] }) end
  end
end

---Keep the content cell of a blank inline row reachable until the next key.
---@param session table
function M.hold_blank(session)
  local window = vim.api.nvim_get_current_win()
  if blank_cursor and blank_cursor.window == window and blank_cursor.session == session then return end
  if blank_cursor then M.release_blank(blank_cursor.session) end
  blank_cursor = { session = session, window = window, virtualedit = vim.wo[window].virtualedit }
  vim.on_key(function() M.release_blank(session) end, blank_keys)
  vim.wo[window].virtualedit = "all"
end

---@param session table
---@param selection boolean Whether the explicit gutter selection is active.
---@param previous? integer Previous one-based cursor row in the current window.
---@param diff_only? boolean Leave non-diff prefixes alone in mixed documents.
---@return integer? gap_row Zero-based focused control row.
function M.normalize(session, selection, previous, diff_only)
  if session.status ~= "Applied" or session.applying or session.editable.suspended
    or vim.api.nvim_get_current_buf() ~= session.buffer then return end
  local mode = vim.api.nvim_get_mode().mode
  M.release_blank(session)
  local visual = mode == "v" or mode == "V" or mode == "\22"
  if mode ~= "n" and not visual then return end
  local position = vim.fn.getcurpos()
  if selection then
    local anchor = vim.fn.getpos("v")[2]
    session.gutter_selection = { window = vim.api.nvim_get_current_win(),
      first = math.min(anchor, position[2]), last = math.max(anchor, position[2]) }
  end
  local bounds, excluded, omitted = M.bounds(session, position[2])
  if excluded and visual and not selection then
    -- Starting Visual on an omission must not silently select the next edit.
    if omitted and vim.fn.line("v") == position[2] then
      if bounds and bounds.gap then return position[2] - 1 end
      return
    end
    local step = previous and previous > position[2] and -1 or 1
    local target = adjacent_row(session, position[2], step) or adjacent_row(session, position[2], -step)
    if not target then return end
    vim.api.nvim_win_set_cursor(0, { target, position[3] - 1 })
    position = vim.fn.getcurpos()
    bounds = M.bounds(session, target)
  end
  if bounds and (bounds.gap or bounds.extraction_label) then return position[2] - 1 end
  if not bounds or (not selection and not bounds.diff and (diff_only or visual)) then return end
  local text = vim.api.nvim_buf_get_lines(session.buffer, position[2] - 1, position[2], true)[1]
  local column, offset = position[3] - 1, position[4]
  local padding = M.padding(session, bounds)
  if selection then
    column, offset = bounds.column, 0
  elseif padding > 0 then
    column, offset = math.max(column, padding), 0
  elseif #text <= bounds.column or column <= bounds.column then
    column, offset = bounds.column, bounds.width
    if bounds.diff and #text <= bounds.column then
      M.hold_blank(session)
    end
  elseif column >= #text then
    column, offset = #text - 1, 0
    while column > 0 and text:byte(column + 1) >= 128 and text:byte(column + 1) < 192 do column = column - 1 end
  else
    offset = 0
  end
  if column ~= position[3] - 1 or offset ~= position[4] then
    local window, virtualedit
    if not selection and padding > 0 and column == #text then
      -- A blank source row ends at its gutter. Position the cursor one cell past the prefix.
      window = vim.api.nvim_get_current_win()
      virtualedit = vim.wo[window].virtualedit
      vim.wo[window].virtualedit = "onemore"
    end
    vim.fn.setpos(".", { 0, position[2], column + 1, offset })
    if window then vim.wo[window].virtualedit = virtualedit end
  end
end

local function control_background(window, row)
  return vim.api.nvim_win_get_cursor(window)[1] == row + 1 and "ForgeDiffGapFocus" or "ForgeDiffGap"
end

---Color the selectable caption and its virtual indent independently in each window.
---@param session table
---@param window integer
---@param row integer
---@param namespace integer
---@param layout ForgeRowLayout
function M.draw_extraction_label(session, window, row, namespace, layout)
  local background = control_background(window, row)
  vim.api.nvim_buf_set_extmark(session.buffer, namespace, row, 0, {
    end_row = row + 1, end_col = 0, hl_eol = true, hl_group = background,
    line_hl_group = background, priority = 95, ephemeral = true,
  })
  vim.api.nvim_buf_set_extmark(session.buffer, namespace, row, 0, {
    virt_text = { { string.rep(" ", layout.width), background } }, virt_text_win_col = 0,
    hl_mode = "replace", priority = 101, ephemeral = true,
  })
end

---Paint the control per window. Native linewise Visual also colors empty
---columns after the gutter, so cover those cells when crossing the bar.
---@param session table
---@param window integer
---@param row integer
---@param namespace integer
---@param layout ForgeRowLayout
---@param selected boolean
function M.draw_gap(session, window, row, namespace, layout, selected)
  local explicit = selected and session.gutter_selection and session.gutter_selection.window == window
  local background = explicit and "Visual" or control_background(window, row)
  local chunks, column = {}, 0
  local function pad(count)
    if count > 0 then chunks[#chunks + 1] = { string.rep(" ", count), background } end
  end
  for _, insertion in ipairs(layout.insertion) do
    pad(insertion.position.column - column)
    column = math.max(column, insertion.position.column) + insertion.width
    for _, chunk in ipairs(insertion.chunk) do
      local group = explicit and background or { chunk.capture, background }
      chunks[#chunks + 1] = { chunk.text, group }
    end
  end
  -- Empty physical rows have no cells beyond the gutter for an ephemeral
  -- line highlight to cover. Paint through the right edge in this window.
  pad(vim.api.nvim_win_get_width(window) - column)
  vim.api.nvim_buf_set_extmark(session.buffer, namespace, row, 0, {
    virt_text = chunks, virt_text_win_col = 0, line_hl_group = background,
    hl_mode = "replace", priority = 65534, ephemeral = true,
  })
end

local function cover_header(buffer, namespace, row, column, chunks)
  local function overlay(start, text)
    vim.api.nvim_buf_set_extmark(buffer, namespace, row, start, {
      virt_text = text, virt_text_pos = "overlay", hl_mode = "replace", priority = 65534, ephemeral = true,
    })
  end
  local height = vim.api.nvim_win_text_height(0, { start_row = row, end_row = row })
  if height.all - height.fill == 1 then return overlay(column, chunks) end
  -- A virtual overlay stops at the right edge. Anchor each character of a
  -- wrapped heading to its own byte so linebreak and wide glyphs stay aligned.
  for _, chunk in ipairs(chunks) do
    for _, character in ipairs(vim.fn.split(chunk[1], [[\zs]])) do
      overlay(column, { { character, chunk[2] } })
      column = column + #character
    end
  end
end

---Keep native Visual from coloring presentation bytes between the two endpoints.
---@param session table
---@param row integer
---@param namespace integer
---@param entry ForgeDecoratedEntry
---@param relative integer
---@param prefix integer
function M.exclude(session, row, namespace, entry, relative, prefix)
  local bounds = entry.row_layout[relative]
  if entry.hunk_gap and entry.hunk_gap[relative] then
    local text = vim.api.nvim_buf_get_lines(session.buffer, row, row + 1, false)[1]
    local start = math.max(prefix, bounds and M.padding(session, bounds) or 0)
    cover_header(session.buffer, namespace, row, start, { { text:sub(start + 1), "ForgeHunkBoundary" } })
  elseif entry.hunk_header and entry.hunk_header[relative] then
    local text = vim.api.nvim_buf_get_lines(session.buffer, row, row + 1, false)[1]
    local chunks, column = {}, prefix
    for _, span in ipairs(entry.metadata.decoration) do
      if span.range.start.row == relative and (span.capture == "ForgeAddRange" or span.capture == "ForgeDeleteRange") then
        local first, last = prefix + span.range.start.column, prefix + span.range["end"].column
        chunks[#chunks + 1] = { text:sub(column + 1, first), "ForgeHunkHeader" }
        chunks[#chunks + 1] = { text:sub(first + 1, last), span.capture }
        column = last
      end
    end
    chunks[#chunks + 1] = { text:sub(column + 1), "ForgeHunkHeader" }
    cover_header(session.buffer, namespace, row, prefix, chunks)
  end
  if bounds and bounds.diff and bounds.insertion[1].overlay and bounds.column > 0 then
    vim.api.nvim_buf_set_extmark(session.buffer, namespace, row, 0, {
      virt_text = { { string.rep(" ", bounds.column), "Normal" } }, virt_text_win_col = 0,
      hl_mode = "replace", priority = 65534, ephemeral = true,
    })
  end
end

function M.highlight(session, window, row, namespace, preview)
  local selection = session.gutter_selection
  if not selection or selection.window ~= window or row + 1 < selection.first or row + 1 > selection.last then return end
  if preview then
    vim.api.nvim_buf_set_extmark(session.buffer, namespace, row, 0, {
      virt_text = { { preview.text, "Visual" } }, virt_text_win_col = preview.column,
      priority = 65535, hl_mode = "replace", ephemeral = true,
    })
    return
  end
  vim.api.nvim_buf_set_extmark(session.buffer, namespace, row, 0, {
    end_row = row + 1, end_col = 0, hl_group = "Visual", line_hl_group = "Visual",
    hl_eol = true, priority = 65535, ephemeral = true,
  })
  local bounds = M.bounds(session, row + 1)
  local origin = vim.api.nvim_win_get_position(window)[2] + 1
  for _, entry in ipairs(bounds and bounds.insertion or {}) do
    local chunks = {}
    for _, chunk in ipairs(entry.chunk) do
      chunks[#chunks + 1] = { chunk.text, "Visual" }
    end
    local location = session.decoration_location and session.decoration_location(row)
    local prefix = location and location.display_indent or 0
    local physical_column = entry.position.column == 0 and 0 or entry.position.column + prefix
    local screen = vim.fn.screenpos(window, row + 1, physical_column + 1)
    local column = entry.position.column == 0 and 0
      or screen.col - origin - vim.fn.getwininfo(window)[1].textoff
    if screen.row > 0 and column >= 0 then
      vim.api.nvim_buf_set_extmark(session.buffer, namespace, row, physical_column, {
        virt_text = chunks, virt_text_win_col = column, priority = 65535, hl_mode = "replace", ephemeral = true,
      })
    end
  end
  local location = session.decoration_location and session.decoration_location(row)
    or require("forge.buffer").locate(session, row, 0)
  local node = location and session.sequence.node[location.block]
  if not location or not node then return end
  if location.position.row ~= 0 then return end
  ---@type ForgeContentLayout?
  local layout = node.entry.metadata.layout
  local marker = layout and require("forge.content_layout").marker(node.entry)
  if layout and marker and layout.indent > 2 then
    vim.api.nvim_buf_set_extmark(session.buffer, namespace, row, 0, {
      virt_text = { { marker.text, "Visual" } }, virt_text_win_col = layout.indent - 4,
      priority = 65535, hl_mode = "replace", ephemeral = true,
    })
  end
end

return M
