local M = {}
local sessions = setmetatable({}, { __mode = "v" })
local window_state = {}
local cooperative = require("forge.cooperative")
local heading_display, full_display = { display = "heading" }, { display = "full" }

function M.validate(sequence, changed, retired, state, read_row, validate_boundary)
  local seen, affected = {}, {}
  local function position(block, value)
    local node = assert(sequence.node[block], "fold endpoint block is missing")
    assert(type(value) == "table" and type(value.row) == "number" and type(value.column) == "number",
      "invalid fold position")
    assert(value.row >= 0 and value.row == math.floor(value.row) and value.row <= node.entry.row_count
      and value.column >= 0 and value.column == math.floor(value.column), "invalid fold position")
    local _, start = sequence:position(block)
    if value.row == node.entry.row_count then
      assert(value.column == 0, "invalid fold end column")
    elseif validate_boundary then
      assert(validate_boundary(start + value.row, value.column), "fold splits UTF-8")
    else
      local text = assert(read_row(start + value.row), "fold row is missing")
      local byte = text:byte(value.column + 1)
      assert(value.column <= #text and (not byte or byte < 128 or byte >= 192), "fold splits UTF-8")
    end
    return start + value.row, value.column
  end
  local function validate(owner, fold)
    assert(type(fold.id) == "string" and #fold.id > 0 and not fold.id:find("%c"),
      "invalid fold identity")
    assert(not seen[fold.id], "duplicate fold identity")
    seen[fold.id] = true
    assert(type(fold.closed) == "boolean", "invalid fold closed state")
    assert(fold.collapsed_suffix == nil or (type(fold.collapsed_suffix) == "string"
      and not fold.collapsed_suffix:find("%c")), "invalid fold summary suffix")
    assert(fold.collapse_children == nil or type(fold.collapse_children) == "boolean", "invalid fold child policy")
    assert(fold.expand_children == nil or type(fold.expand_children) == "boolean", "invalid fold expansion policy")
    assert(not (fold.collapse_children and fold.expand_children), "conflicting fold child policies")
    local previous = state and state.record[fold.id]
    assert(not previous or previous.owner == owner or changed[previous.owner] or retired[previous.owner],
      "duplicate fold identity")
    local start_row, start_column = position(owner, fold.start)
    if fold.heading_start then
      local heading_row, heading_column = position(fold.heading_start.block, fold.heading_start.position)
      assert(heading_row < start_row or (heading_row == start_row and heading_column <= start_column),
        "fold heading follows its start")
    end
    local end_row, end_column = position(fold["end"].block, fold["end"].position)
    assert(start_row < end_row or (start_row == end_row and start_column < end_column), "empty or reversed fold")
  end
  for owner in pairs(changed) do
    local list = sequence.node[owner].entry.metadata.fold or {}
    assert(type(list) == "table" and vim.tbl_count(list) == #list, "expected fold array")
    for _, fold in ipairs(list) do validate(owner, fold) cooperative.checkpoint() end
    cooperative.checkpoint()
  end
  if state then
    for _, set in ipairs({ changed, retired }) do
      for endpoint in pairs(set) do
        for id in pairs(state.endpoint[endpoint] or {}) do affected[id] = true end
      end
    end
    for id in pairs(affected) do
      local record = state.record[id]
      if not changed[record.owner] and not retired[record.owner] then validate(record.owner, record.fold) end
    end
  end
end

local function remove_boundary(session, record)
  session.sequence:fold_boundary(record.owner, "start:" .. record.fold.id)
  session.sequence:fold_boundary(record.fold["end"].block, "end:" .. record.fold.id)
end

local function add_boundary(session, record)
  local fold = record.fold
  local finish = fold["end"].position
  session.sequence:fold_boundary(record.owner, "start:" .. fold.id, fold.start.row, 1)
  session.sequence:fold_boundary(fold["end"].block, "end:" .. fold.id,
    finish.row + (finish.column > 0 and 1 or 0), -1)
end

---@param view table
local function stop_progress(view)
  if view.stop_progress then view.stop_progress() end
  view.stop_progress, view.progress_capture = nil, nil
end

---@param window integer
---@param view table
local function update_progress(window, view)
  local session = view.session
  if not session.progress_marker then return stop_progress(view) end
  if view.stop_progress then return end
  local highlights = require("forge.infra.highlights")
  local start = vim.uv.now()
  view.progress_capture = highlights.progress_marker(0)
  view.stop_progress = require("forge.infra.render_loop").every(50, function(now)
    local id = session.progress_marker
    if not id or not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= session.buffer then
      return stop_progress(view)
    end
    local capture = highlights.progress_marker(now - start)
    if session.applying or capture == view.progress_capture or not session.sequence.node[id] then return end
    view.progress_capture = capture
    local _, row = session.sequence:position(id)
    vim.api.nvim__redraw({ win = window, range = { row, row + 1 }, valid = false, flush = false })
  end, start)
end

---@param session table
---@param prepared table
---@param replace_all boolean
function M.update(session, prepared, replace_all)
  if replace_all or not session.fold then session.fold = { record = {}, owner = {}, endpoint = {}, wide_heading = {} } end
  local state, affected = session.fold, {}
  local retained = {}
  local previous = session.progress_marker
  if replace_all or previous and (prepared.retired[previous] or prepared.changed[previous]) then
    session.progress_marker = nil
  end
  for owner in pairs(prepared.changed) do
    local layout = prepared.block[owner].metadata.layout
    local marker = layout and layout.marker
    if marker and marker ~= vim.NIL and marker.capture == "ForgeHarnessProgress" then
      session.progress_marker = owner
    end
    for _, fold in ipairs(prepared.block[owner].metadata.fold or {}) do
      local previous = state.record[fold.id]
      if prepared.retain_folds and previous and previous.owner == owner and vim.deep_equal(previous.fold, fold) then
        retained[fold.id] = true
      end
    end
    cooperative.checkpoint()
  end
  for _, changed in ipairs({ prepared.changed, prepared.retired }) do
    for owner in pairs(changed) do
      for id in pairs(state.owner[owner] or {}) do affected[id] = true end
      for id in pairs(state.endpoint[owner] or {}) do affected[id] = true end
    end
  end
  for id in pairs(affected) do
    local record = state.record[id]
    if prepared.retain_folds and (retained[id] or not prepared.changed[record.owner] and not prepared.retired[record.owner]) then
      affected[id] = nil
    end
  end
  for id in pairs(affected) do
    local record = state.record[id]
    remove_boundary(session, record)
    if prepared.changed[record.owner] or prepared.retired[record.owner] then
      state.owner[record.owner][id] = nil
      if record.fold.heading_start then
        local heading = record.fold.heading_start.block
        state.endpoint[heading][id] = nil
        if not next(state.endpoint[heading]) then state.endpoint[heading] = nil end
      end
      local endpoint = record.fold["end"].block
      if state.endpoint[endpoint] then
        state.endpoint[endpoint][id] = nil
        if not next(state.endpoint[endpoint]) then state.endpoint[endpoint] = nil end
      end
      if not next(state.owner[record.owner]) then state.owner[record.owner] = nil end
      if state.wide_heading then state.wide_heading[id] = nil end
      state.record[id] = nil
    end
  end
  for owner in pairs(prepared.changed) do
    for _, fold in ipairs(prepared.block[owner].metadata.fold or {}) do
      if not retained[fold.id] then
        assert(not state.record[fold.id], "duplicate fold identity")
        state.record[fold.id] = { owner = owner, fold = fold }
        state.owner[owner] = state.owner[owner] or {}
        state.owner[owner][fold.id] = true
        if state.wide_heading and (fold.heading_start and fold.heading_start.block ~= owner
          or fold.start.row == prepared.block[owner].row_count) then
          state.wide_heading[fold.id] = true
        end
        if fold.heading_start then
          local heading = fold.heading_start.block
          state.endpoint[heading] = state.endpoint[heading] or {}
          state.endpoint[heading][fold.id] = true
        end
        state.endpoint[fold["end"].block] = state.endpoint[fold["end"].block] or {}
        state.endpoint[fold["end"].block][fold.id] = true
        affected[fold.id] = true
      end
    end
    cooperative.checkpoint()
  end
  if replace_all and not session.sequence.compact_runs then
    session.sequence:initialize_folds(state.record)
  else
    for id in pairs(affected) do
      if state.record[id] then add_boundary(session, state.record[id]) end
      cooperative.checkpoint()
    end
  end
  state.changed = affected
  if previous ~= session.progress_marker then
    for window, view in pairs(window_state) do
      if view.session == session then update_progress(window, view) end
    end
  end
  if not session.fragment then sessions[session.buffer] = session end
end

function M.display(entry)
  local state = entry.metadata.node
  if state and state ~= vim.NIL then return state end
  for _, range in ipairs(entry.metadata.fold or {}) do
    if range.start.row == 0 and range.closed then return heading_display end
  end
  return full_display
end

local function guide_capture(session, entry)
  local layout = entry.metadata.layout
  local marker = layout and layout.marker
  if layout and layout.indent == 2 and marker and marker ~= vim.NIL then
    local capture = marker.capture
    if capture == "ForgeHarnessPrompt" or capture == "ForgeHarnessUnconfirmedPrompt" then
      return entry.metadata.marker_highlight or capture
    end
    return "ForgeHarnessMessageGuide"
  end

  local node = entry.metadata.node
  local ancestor = node and node ~= vim.NIL and node.parent or entry.metadata.content_node
  while type(ancestor) == "string" do
    local owner = session.node_owner[ancestor]
    local parent = owner and session.sequence.node[owner]
    if not parent then return nil end
    local parent_layout = parent.entry.metadata.layout
    local parent_marker = parent_layout and parent_layout.marker
    if parent_layout and parent_layout.indent == 2 and parent_marker and parent_marker ~= vim.NIL then
      return "ForgeHarnessMessageGuide"
    end
    ancestor = session.node_parent[ancestor]
  end
end

local function guide_is_last(session, block, position)
  local exchange = block.entry.metadata.transcript_exchange
  if type(exchange) ~= "string" or position.row ~= block.entry.row_count - 1 then return false end
  local index = session.sequence:position(block.id)
  for next_index = index + 1, session.sequence:count() - 1 do
    local entry = session.sequence:at(next_index).entry
    local next_exchange = entry.metadata.transcript_exchange
    if type(next_exchange) == "string" and next_exchange ~= exchange then break end
    -- An adjacent session event has its own gutter marker at the end of the exchange.
    if entry.row_count > 0 and guide_capture(session, entry) then return false end
    if next_exchange ~= exchange then break end
  end
  return true
end

local function guides_enabled(buffer)
  return vim.bo[buffer].filetype == "ForgeHarness" and vim.b[buffer].forge_transcript_guides ~= false
end

local function guide_ends_exchange(session, window, block, position, screen_row)
  if not guide_is_last(session, block, position) then return false end
  local row = vim.v.lnum - 1
  local height = vim.api.nvim_win_text_height(window, { start_row = row, end_row = row })
  return screen_row == height.all - height.fill - 1
end

function M.sign()
  local window = tonumber(vim.g.statusline_winid) or vim.api.nvim_get_current_win()
  local buffer = vim.api.nvim_win_get_buf(window)
  local session = sessions[buffer]
  if not session or session.status ~= "Applied" or session.applying then return "  " end
  local selection = session.gutter_selection
  local selected = selection and selection.window == window
    and vim.v.lnum >= selection.first and vim.v.lnum <= selection.last
  local blank = selected and "%#Visual#  %*" or "  "
  local screen_row = vim.v.virtnum
  if screen_row < 0 then return blank end
  local location = require("forge.buffer").locate(session, vim.v.lnum - 1, 0)
  local node = location and session.sequence.node[location.block]
  if not location or not node then return blank end
  local status = node and node.entry.metadata.status
  if screen_row == 0 and status and status ~= vim.NIL and location.position.row == status.row then
    if not selected then return "%s" end
    local sign = vim.api.nvim_eval_statusline("%s", { winid = window, use_statuscol_lnum = vim.v.lnum }).str
    return "%#Visual#" .. sign:gsub("%%", "%%%%") .. "%*"
  end
  local layout = node.entry.metadata.layout
  if location.position.row == 0 and screen_row == 0 and layout and layout.indent == 2 then
    local marker = require("forge.content_layout").marker(node.entry)
    if marker then
      local view = window_state[window]
      local progress = node.id == session.progress_marker and view and view.progress_capture
      local icon = node.id == session.progress_marker and "◉" or marker.text
      return "%#" .. (selected and "Visual" or progress or marker.capture) .. "#" .. icon .. " %*"
    end
  end
  if not guides_enabled(buffer) then return blank end
  local capture = guide_capture(session, node.entry)
  if not capture then return blank end
  local glyph = guide_ends_exchange(session, window, node, location.position, screen_row) and "╰" or "│"
  return "%#" .. (selected and "Visual" or capture) .. "#" .. glyph .. " %*"
end


function M.register(session) sessions[session.buffer] = session end

function M.closed(session, id)
  local choice = session.block_view and session.block_view.choice[id]
  if choice ~= nil then return choice end
  local record = session.fold and session.fold.record[id]
  if not record then
    local header = session.source_entry and session.source_entry[id]
    return header ~= nil and header.compact == true
  end
  return record.fold.closed
end

function M.at(session, row, include_body)
  local selected, extent
  local state = session.fold
  if not state then return end
  if session.source_entry then
    local position = session.decoration_location and session.decoration_location(row)
    local node = position and session.sequence.node[position.block]
      or not session.decoration_location and session.sequence:locate(row)
    local header = node and session.source_entry[node.id]
    if header and header.compact then
      return { owner = node.id, fold = { id = node.id, start = { row = 0, column = 0 },
        ["end"] = { block = node.id, position = { row = 1, column = 0 } }, closed = true } }
    end
  end
  local function consider(record)
    local body = include_body == true or type(include_body) == "function" and include_body(record.fold.id)
    local visible = not session.refresh_source_view or require("forge.block_view").contains(
      session.block_view, record.owner, record.fold.start.row)
    local _, start = session.sequence:position(record.owner)
    local _, finish = session.sequence:position(record.fold["end"].block)
    if visible and start and finish then
      start = start + record.fold.start.row
      finish = finish + record.fold["end"].position.row
      local heading = record.fold.heading_start
      local first = heading and select(2, session.sequence:position(heading.block)) + heading.position.row or start
      if session.physical_row then
        first = session.physical_row(first)
        start = session.physical_row(start)
        finish = session.physical_row(finish)
      end
      if row >= first and row <= (body and finish - 1 or start)
        and (not extent or finish - start < extent) then
        selected, extent = record, finish - start
      end
    end
  end
  if not include_body and state.wide_heading and not session.physical_row then
    local node = session.sequence:locate(row)
    if node then
      for id in pairs(state.owner[node.id] or {}) do consider(state.record[id]) end
    end
    -- Multi-block headings and starts at an exclusive block boundary can cover another owner.
    for id in pairs(state.wide_heading) do consider(state.record[id]) end
  else
    for _, record in pairs(state.record) do consider(record) end
  end
  return selected
end

function M.set_open(session, window, id, opening, command)
  if session.status ~= "Applied" or session.applying or session.update_pending then return false end
  if session.node_action then return session.node_action(id, opening, window, command or (opening and "open" or "close")) end
  return require("forge.buffer").set_expansion(session, id, opening)
end

function M.toggle_heading(session, window, options)
  if session.status ~= "Applied" or session.applying or session.update_pending then return false end
  local cursor = vim.api.nvim_win_get_cursor(window)
  local location = require("forge.buffer").locate(session, cursor[1] - 1, cursor[2])
  local entry = location and session.block[location.block]
  if options and options.on_declaration_toggle and entry and #(entry.metadata.collapse or {}) > 0 then
    options.on_declaration_toggle()
    return true
  end
  local record = M.at(session, cursor[1] - 1, options and options.include_body)
  if not record then return false end
  local opening = M.closed(session, record.fold.id)
  if options and options.before_toggle and options.before_toggle(record.fold.id, opening) == false then return true end
  local result = M.set_open(session, window, record.fold.id, opening, "toggle")
  if result and options and options.on_toggled then options.on_toggled(record.fold.id, not opening) end
  return result
end

function M.collapse_parent(session, window)
  local record = M.at(session, vim.api.nvim_win_get_cursor(window)[1] - 1, true)
  if not record then return false end
  return M.set_open(session, window, record.fold.id, false)
end

function M.attach(session, window)
  M.register(session)
  if window_state[window] and window_state[window].session == session then
    return update_progress(window, window_state[window])
  end
  M.release(window)
  local saved = { session = session }
  for _, name in ipairs({ "foldmethod", "foldenable", "foldcolumn" }) do saved[name] = vim.wo[window][name] end
  window_state[window] = saved
  update_progress(window, saved)
  if session.show_exchange_timestamps and session.timestamps and session.sequence:count() > 0 and session.timestamps[session.sequence:at(0).id] then
    require("forge.timestamps").show_first(window)
  end
  local options = vim.wo[window][0]
  options.foldenable = false
  options.foldmethod = "manual"
  options.foldcolumn = "0"
end

function M.release(window)
  local saved = window_state[window]
  if not saved then return end
  stop_progress(saved)
  window_state[window] = nil
  if vim.api.nvim_win_is_valid(window) then
    for _, name in ipairs({ "foldmethod", "foldenable", "foldcolumn" }) do vim.wo[window][0][name] = saved[name] end
  end
end

function M.detach(session)
  sessions[session.buffer] = nil
  for window, saved in pairs(window_state) do if saved.session == session then M.release(window) end end
end

return M
