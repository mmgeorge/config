local M = {}
local rows = require("forge.views.status.row_map")
local windows = require("forge.buffer_view")
local gutter = require("forge.gutter")

-- Hold immutable addresses from the last paint. The thread owner can remove
-- its annotation before the renderer starts replacing the old physical rows.
---@param session ForgeStatusReplica
---@param projection ForgeDraftCommentProjection
function M.cards(session, projection)
  local cards = { rows = {}, threads = {} }
  for _, range in ipairs(projection.range_list) do
    local annotation = range.annotation
    local thread = { header = range.first_row, folded = range.folded, messages = {} }
    cards.threads[annotation.id] = thread
    local function span(first, last, message)
      if last < first then return end
      local address = message and table.concat({ message.session_id, message.exchange_id,
        message.stream_id or "", message.target or "answer" }, "\0") or "header"
      local item = { first = first, last = last }
      thread.messages[address] = item
      if message then
        local exchange = message.exchange_id
        local parts = thread.messages[exchange] or {}
        thread.messages[exchange] = parts
        parts[message.target or "answer"] = item
      end
      for row = first, last do
        cards.rows[row] = { id = annotation.id, source = projection.source_row_by_line[annotation.source_line],
          address = address, message = message, offset = row - first }
      end
    end
    local starts = range.reply_start_list or {}
    span(range.first_row, (starts[1] or range.last_row + 1) - 1, annotation.message)
    for i, first in ipairs(starts) do
      local reply = annotation.replies and annotation.replies[i]
      span(first, (starts[i + 1] or range.last_row + 1) - 1, reply and reply.message)
    end
  end
  session.status_cards = cards
end

local function message_row(session, card)
  local thread = session.status_cards and session.status_cards.threads[card.id]
  if not thread then return end
  if thread.folded then return thread.header end
  local message = thread.messages[card.address]
  if message then return math.min(message.first + card.offset, message.last) end
  local exchange = card.message and thread.messages[card.message.exchange_id]
  if exchange then
    local next_message = exchange.answer or exchange.prompt
    if next_message then return next_message.first end
  end
  return thread.header
end

local function cursor_signature(session, window)
  local position = vim.api.nvim_win_get_cursor(window)
  local located = session.locate(position[1] - 1, position[2])
  if located then return { located.block, located.position.row, position[2] } end
end

---@class ForgeFileReservation
---@field window integer
---@field action string

local file_moves = {
  stage = { unstaged = true, untracked = true, ignored = true, conflicted = true },
  unstage = { staged = true, ignored = true },
  ignore = { unstaged = true, untracked = true, staged = true },
  viewed = { unstaged = true },
  unviewed = { staged = true },
}

---Reserve successive file targets without scrolling through the outgoing file.
---@param state ForgeNativeStatus
---@param window integer
---@param input table
---@return boolean submit
---@return function? release
function M.reserve_file(state, window, input)
  local session, id = state.replica, input.location.id
  local sections = file_moves[input.action]
  local model = input.location.kind == "file" and session.file[id]
  if not model or model.owner or not sections or not sections[model.record.section] then return true end
  local view = session.inventory.view
  local review = input.action == "viewed" or input.action == "unviewed"
  if review and not (view.kind == "comparison" and view.worktree)
    or not review and view.kind ~= "status" then return true end
  -- Public-only staging can leave private edits under the same heading.
  local diff_view = session.inventory.diff_view
  if input.action ~= "ignore" and diff_view and diff_view.visibility == "public"
    and not (input.action == "unstage" and model.record.section == "ignored") then return true end
  state.pending_file = state.pending_file or {}
  local pending = state.pending_file
  if pending[id] then
    if pending[id].window ~= window or pending[id].action ~= input.action then return false end
    id = rows.next_file(session, id, pending)
    if not id then return false end
    input.location = { kind = "file", id = id }
  end
  pending[id] = { window = window, action = input.action }
  return true, function() pending[id] = nil end
end

---Remember the addressed edit independently of the window at publication.
---@param session ForgeStatusReplica
---@param window integer
---@param input table
---@param selection? table
function M.begin(session, window, input, selection)
  if input.action ~= "stage" and input.action ~= "unstage" and input.action ~= "viewed" and input.action ~= "unviewed" then return end
  local first, last
  for _, location in ipairs(selection and selection.target or { input.location }) do
    local edit = true
    if selection and location.kind == "body" then
      local entry = session.block[location.block]
      local anchor = entry and entry.metadata.source_anchor
      edit = type(anchor) == "table" and (type(anchor.before) == "table") ~= (type(anchor.after) == "table")
        and not (entry.hunk_header and entry.hunk_header[location.position.row])
    end
    if edit then first, last = first or location, location end
  end
  if not last then return end
  session.advance[window] = { view = input.view, sequence = input.sequence, first = first, last = last,
    action = input.action, lines = selection ~= nil, cursor = cursor_signature(session, window) }
end

---@param session ForgeStatusReplica
---@param window integer
---@param event string
function M.moved(session, window, event)
  local pending = session.advance[window]
  if not pending or session.view_transaction or session.applying then return end
  if event == "WinScrolled" or event == "BufLeave" or event == "ModeChanged"
    or not vim.deep_equal(pending.cursor, cursor_signature(session, window)) then
    session.advance[window] = nil
  end
end

---@param session ForgeStatusReplica
---@param change? {snapshot?: table, updates?: table[], body?: table, origin?: table}
---@return table?
function M.prepare(session, change)
  change = change or {}
  if not session.inventory then return end
  local view = session.inventory.view
  if view.kind ~= "status" and not (view.kind == "comparison" and view.worktree) and not change.body then return end
  local cache = { old = {}, new = {}, match = {}, paths = {}, removed = {}, command = {},
    affected = {}, untouched = change.updates ~= nil or change.body ~= nil }
  local function accept(origin)
    cache.index_edit = true
    for window, pending in pairs(session.advance) do
      if type(origin) == "table" and pending.view == origin.view and pending.sequence == origin.sequence then
        session.advance[window] = nil
        if vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == session.buffer
          and vim.deep_equal(pending.cursor, cursor_signature(session, window)) then
          cache.command[window] = pending
        end
      end
    end
  end
  if change.origin then accept(change.origin) end
  if change.body then
    local history = require("forge.status_history")
    local owner = history.owner(session, change.body.document)
    if owner then
      cache.affected[history.file_key(owner, change.body.file)] = true
    elseif change.body.document == session.document then
      cache.affected[change.body.file] = true
    end
  end
  if change.snapshot then
    local files = change.snapshot
    for id, model in pairs(files) do
      local file = model.record
      local section = file.section == "untracked" and "unstaged" or file.section
      cache.paths[section .. "\0" .. file.path] = id
    end
    for id in pairs(session.file) do if not files[id] then cache.removed[id] = true end end
  end
  for _, update in ipairs(change.updates or {}) do
    if update.document == session.document and update.delta.next > session.revision then
      local delta = update.delta
      for _, id in ipairs(delta.removed or {}) do cache.removed[id], cache.affected[id] = true, true end
      for _, delivery in ipairs(update.body or {}) do cache.affected[delivery.file] = true end
      for _, file in ipairs(delta.file or {}) do
        cache.affected[file.id] = true
        local section = file.section == "untracked" and "unstaged" or file.section
        cache.paths[section .. "\0" .. file.path] = file.id
      end
      if update.phase == "accepted" or (update.origin and
        (update.origin.action == "viewed" or update.origin.action == "unviewed")) then accept(update.origin) end
    end
  end
  return cache
end

local function content(session, row)
  local text = vim.api.nvim_buf_get_lines(session.buffer, row, row + 1, false)[1] or ""
  local bounds = gutter.bounds(session, row + 1)
  local prefix = bounds and gutter.padding(session, bounds) or 0
  return text:sub(prefix + 1), prefix, bounds
end

local function address(session, point, cache)
  local old = rows.capture(session, point.original_row, cache)
  if not old then return end
  local text, prefix = content(session, point.original_row)
  old.cells = vim.fn.strdisplaywidth(text:sub(1, math.max(0, point.column - prefix)))
  return old
end

local function command_address(session, location, cache)
  if location.kind == "file" then
    local row = rows.physical(session, "file:" .. location.id)
    if row then return rows.capture(session, row, cache) end
  end
  if location.kind ~= "body" then return end
  local offset = require("forge.node_projection").visible_position(session.projection.mapping,
    location.block, location.position.row)
  local row = rows.physical(session, location.block, offset or location.position.row)
  if row then return rows.capture(session, row, cache) end
end

---@param session ForgeStatusReplica
---@param saved ForgeRetainedView
---@param cache table
---@return table?
function M.capture(session, saved, cache)
  local current = address(session, saved, cache)
  local command = not saved.selection and cache.command[saved.window]
  local first, last
  if command then
    first = command_address(session, command.first, cache)
    last = command.first == command.last and first or command_address(session, command.last, cache)
    if not last and command.last.kind ~= "section" then command = nil end
  end
  if not current and not last then
    if not command or command.last.kind ~= "section" then return end
    current = { row = saved.original_row, heading = saved.original_row, section = command.last.section, cells = 0 }
  end
  local screen = {}
  local window = saved.window
  local height = vim.api.nvim_win_get_height(window)
  if current and current.stable and not command then
    if current.card then screen[current.row] = windows.screen_row(window, current.row, 0) end
  else
    local stop = math.min(saved.view.topline + height, vim.api.nvim_buf_line_count(session.buffer))
    for row = saved.view.topline - 1, stop - 1 do screen[row] = windows.screen_row(window, row, 0) end
  end
  screen[saved.original_row] = saved.screen or screen[saved.original_row]
  local keep_start = command and command.action == "unstage" and not command.lines and command.last.kind == "file"
    and saved.view.topline == 1 and saved.view.skipcol == 0
  return { current = current or last, first = first, last = last, command = command,
    selection = saved.selection and address(session, saved.selection.anchor, cache),
    cache = cache, screen = screen, cursor = saved.original_row, keep_start = keep_start }
end

local function target(session, old, cache, command, inward)
  if old.card and not command then
    local row = message_row(session, old.card)
    if row then return { row = row }, true end
  end
  if old.stable then
    local row = rows.physical(session, old.stable.block, old.stable.offset)
    if row then return { row = row }, true end
  end
  local map, heading = rows.match(session, old, cache)
  if not map then
    if heading.file and command and not command.lines and command.last.kind == "file" then
      return { row = heading.row }, heading.file == old.file
    end
    if heading.file == old.file and not old.item and not command then
      return { row = heading.row }, true
    end
    return heading, false
  end
  local item = old.item
  local same = item.header and map.groups[item.group] or map.matches[item]
  if same and not command then return same, true end
  if inward then return rows.survivor(old, map, inward), false end
  if not command and map.replacements[item] then return map.replacements[item], false end
  local next_row, previous
  if not command or command.lines then
    next_row = rows.survivor(old, map, 1, true)
    previous = rows.survivor(old, map, -1, true)
  end
  return next_row or rows.adjacent(old, map, 1) or previous or rows.adjacent(old, map, -1) or heading, false
end

local function anchor(session, state, destination, same)
  if state.keep_start then return { row = 0, original = 0 } end
  local function pin(row, original, column)
    return { row = row, original = original, column = column, screen = state.screen[original] }
  end
  if same then
    return pin(destination.row, state.current.card and not message_row(session, state.current.card)
      and state.current.row or state.cursor, destination.column)
  end
  local first = state.first or state.current
  local map, heading = rows.match(session, first, state.cache)
  local gap = first.heading or first.row
  if map then
    local item = first.item
    local group = first.body.heading[item.group]
    local whole = state.command and not state.command.lines or group and not map.groups[item.group]
    if not whole then
      local preceding, original = rows.survivor(first, map, -1, true)
      if preceding then return pin(preceding.row, original.row) end
      if group and map.groups[item.group] then return pin(map.groups[item.group].row, group.row) end
    end
    gap = group and group.row or first.row
    local prior = rows.adjacent(first, map, -1)
    if prior then
      for i = #first.body.source, 1, -1 do
        local row = first.body.source[i]
        if row.group < item.group and map.matches[row] then return pin(map.matches[row].row, row.row) end
      end
    end
    if state.screen[gap] then return pin(destination.row, gap) end
    if heading.file == first.file and state.screen[first.heading] then return pin(heading.row, first.heading) end
  end
  if first.previous and first.previous_row and state.screen[first.previous_row] then
    local prior = rows.physical(session, "file:" .. first.previous)
    if prior then return pin(prior, first.previous_row) end
  end
  return pin(destination.row, state.screen[gap] and gap or state.cursor)
end

local function column(session, item, cells)
  if item.control then return 0 end
  local text, prefix, bounds = content(session, item.row)
  if item.column then return item.column end
  if item.header then return prefix end
  if text == "" then return prefix, bounds and bounds.width or 0 end
  if not text:find("[^ -~]") then return prefix + math.min(#text - 1, cells) end
  local low, high = 0, vim.fn.strchars(text, 1) - 1
  while low < high do
    local mid = math.ceil((low + high) / 2)
    local width = vim.fn.strdisplaywidth(text:sub(1, vim.fn.byteidx(text, mid)))
    if width > cells then high = mid - 1 else low = mid end
  end
  return prefix + vim.fn.byteidx(text, low)
end

---@param session ForgeStatusReplica
---@param state table
---@param selecting boolean
---@return table
function M.resolve(session, state, selecting)
  local old = state.last or state.current
  local destination, same = target(session, old, state.cache, state.command)
  local selection, cancel
  if selecting and state.selection then
    local direction = state.selection.row <= old.row and 1 or -1
    local edge = target(session, state.selection, state.cache, nil, direction)
    destination = target(session, old, state.cache, nil, -direction)
    if not edge or not destination or (destination.row - edge.row) * direction < 0 then
      cancel = true
      destination = target(session, old, state.cache)
    else
      selection = { row = edge.row, column = column(session, edge, state.selection.cells) }
    end
  end
  local col, offset = column(session, destination, state.current.card and not message_row(session, state.current.card)
    and 0 or state.current.cells or 0)
  local pin = anchor(session, state, destination, same)
  if same then pin.column = col end
  return { row = destination.row, column = col, offset = offset, anchor = pin, selection = selection, cancel = cancel }
end

---Remember logical reading positions only when actually leaving the view.
---@param session ForgeStatusReplica
---@param window integer
function M.leave(session, window)
  if session.status ~= "Applied" or vim.api.nvim_win_get_buf(window) ~= session.buffer then return end
  local cache = M.prepare(session)
  if not cache then return end
  local cursor = vim.api.nvim_win_get_cursor(window)
  local saved = M.capture(session, { window = window, original_row = cursor[1] - 1,
    column = cursor[2], screen = windows.screen_row(window, cursor[1] - 1, cursor[2]), view = vim.fn.winsaveview() }, cache)
  if saved then saved.tick = vim.api.nvim_buf_get_changedtick(session.buffer) end
  session.reading[window] = saved
end

---Rebase the departed position on the current viewport and discard the bookmark.
---@param session ForgeStatusReplica
---@param window integer
function M.enter(session, window)
  local saved = session.reading[window]
  session.reading[window] = nil
  if not saved or session.status ~= "Applied" or vim.api.nvim_win_get_buf(window) ~= session.buffer
    or saved.tick == vim.api.nvim_buf_get_changedtick(session.buffer) then return end
  local target = M.resolve(session, saved, false)
  local view = vim.fn.winsaveview()
  view.lnum, view.col, view.coladd = target.row + 1, target.column, target.offset or 0
  if target.anchor.screen then
    view.topline = math.max(1, target.anchor.row + 1 - target.anchor.screen)
  end
  target.anchor.original = target.anchor.row
  windows.place(window, view, target.anchor)
end

return M
