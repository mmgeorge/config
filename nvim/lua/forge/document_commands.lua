local keymaps = require("forge.shared.keymaps")
local specs = require("forge.shared.command_specs")
local buffer = require("forge.buffer")
local gutter = require("forge.gutter")
local removals = require("forge.inline_removals")

local M = {}
local window_owner = {}

---Inclusive zero-based rows touched by the active Visual selection.
---@param window integer
---@return integer first
---@return integer last
function M.visual_row_range(window)
  local anchor = vim.fn.getpos("v")[2] - 1
  local cursor = vim.api.nvim_win_get_cursor(window)[1] - 1
  return math.min(anchor, cursor), math.max(anchor, cursor)
end

local function selected_rows(session, first, last)
  assert(session.status == "Applied" and not session.applying, "document changed during selection")
  assert(not require("forge.editable").suspend_generated_text(session.editable), "local edits require acknowledgement before copying gutters")
  if not first then
    local anchor, cursor = vim.fn.getpos("v")[2], vim.api.nvim_win_get_cursor(0)[1]
    first, last = math.min(anchor, cursor), math.max(anchor, cursor)
  end
  local rows = vim.api.nvim_buf_get_lines(session.buffer, first - 1, last, true)
  for index, text in ipairs(rows) do
    local location = session.decoration_location and session.decoration_location(first + index - 2)
      or not session.decoration_location and session.sequence and buffer.locate(session, first + index - 2, 0)
    text = text:sub((location and location.display_indent or 0) + 1)
    rows[index] = text
    local node = location and session.sequence.node[location.block]
    local concealed = {}
    if location and node and vim.wo.conceallevel > 0 and vim.wo.concealcursor:find("v", 1, true) then
      for _, conceal in ipairs(node.entry.metadata.conceal or {}) do
        if conceal.range.start.row == location.position.row and conceal.range["end"].row == location.position.row then
          concealed[#concealed + 1] = conceal
        end
      end
    end
    table.sort(concealed, function(left, right) return left.range.start.column < right.range.start.column end)
    local layout, _, _, deleted = gutter.bounds(session, first + index - 1)
    local function visible_text(start_column, end_column)
      if deleted then return removals.copy(text:sub(start_column + 1, end_column), deleted, start_column, true) end
      local fragment, column = {}, start_column
      for _, conceal in ipairs(concealed) do
        local start = math.max(column, conceal.range.start.column)
        local finish = math.min(end_column, conceal.range["end"].column)
        if start < finish then
          fragment[#fragment + 1] = text:sub(column + 1, start)
          if start == conceal.range.start.column then fragment[#fragment + 1] = conceal.replacement end
          column = finish
        end
      end
      fragment[#fragment + 1] = text:sub(column + 1, end_column)
      return table.concat(fragment)
    end
    if layout then
      local fragment, column = {}, 0
      for _, entry in ipairs(layout.insertion) do
        fragment[#fragment + 1] = visible_text(column, entry.position.column)
        for _, chunk in ipairs(entry.chunk) do fragment[#fragment + 1] = chunk.text end
        column = entry.position.column + (entry.overlay and entry.width or 0)
      end
      fragment[#fragment + 1] = visible_text(column, #text)
      rows[index] = table.concat(fragment)
    else
      rows[index] = visible_text(0, #text)
    end
    local preview = not location and session.preview_gutter and session.preview_gutter(first + index - 2)
    if preview then rows[index] = preview.text .. rows[index] end
    local content = location and node and location.position.row == 0 and node.entry.metadata.layout
    local marker = content and node and require("forge.content_layout").marker(node.entry)
    if content and marker and marker ~= vim.NIL and content.indent > 2 then
      local column = content.indent - 4
      rows[index] = rows[index]:sub(1, column) .. marker.text
        .. rows[index]:sub(column + vim.fn.strdisplaywidth(marker.text) + 1)
    end
    if vim.wo.statuscolumn ~= "" then
      local column = vim.api.nvim_eval_statusline(vim.wo.statuscolumn, {
        winid = vim.api.nvim_get_current_win(), use_statuscol_lnum = first + index - 1,
      }).str
      rows[index] = column .. rows[index]
    end
  end
  return rows
end

-- Only the first characterwise fragment can start partway through the source.
local function source_rows(session, lines, first, column, gaps_only)
  local rows, changed = {}, false
  for index, text in ipairs(lines) do
    local row = first + index - 1
    local bounds, header, _, deleted = gutter.bounds(session, row)
    if deleted then
      local copied = removals.copy(text, deleted, column, not gaps_only)
      changed = changed or copied ~= text
      text = copied
    end
    if gaps_only and not (bounds and bounds.gap) then
      rows[#rows + 1] = text
    elseif header then
      changed = true
    else
      local padding = bounds and bounds.diff and gutter.padding(session, bounds) or 0
      if padding > column then
        text = text:sub(padding - column + 1)
        changed = true
      end
      -- getregion expands the cursor's virtual offset on an empty endpoint into spaces.
      if bounds and bounds.diff and (index == 1 or index == #lines) and text:match("^ +$")
        and #vim.api.nvim_buf_get_lines(session.buffer, row - 1, row, false)[1] == padding then
        text, changed = "", true
      end
      rows[#rows + 1] = text
    end
    column = 0
  end
  return rows, changed
end

local function yank_source(session, event)
  if event.operator ~= "y" or session.status ~= "Applied" then return end
  local first = vim.api.nvim_buf_get_mark(session.buffer, "[")
  local last = vim.api.nvim_buf_get_mark(session.buffer, "]")
  local lines = event.regcontents
  local register = event.regname == "" and '"' or event.regname:lower()
  -- An uppercase register already contains the previous yank.
  local start = event.regname:match("^[A-Z]$") and #lines - (last[1] - first[1]) or 1
  if start < 1 then return end
  local rows, changed
  if session.gutter_selection and event.regtype == "V" then
    rows, changed = selected_rows(session, first[1], last[1]), true
  else
    rows, changed = source_rows(session, start == 1 and lines or vim.list_slice(lines, start),
      first[1], event.regtype == "v" and first[2] or 0, not event.visual or event.regtype:sub(1, 1) == "\22")
  end
  if changed then
    if start > 1 then rows = vim.list_extend(vim.list_slice(lines, 1, start - 1), rows) end
    vim.fn.setreg(register, rows, event.regtype)
  end
end

---Read the active Visual region, including displayed gutters when selected with the gutter command.
---@param session? table
---@return string[]
function M.selection_lines(session)
  local mode = vim.fn.mode()
  local gutter_selection = session and session.gutter_selection
  if mode == "V" and gutter_selection and gutter_selection.window == vim.api.nvim_get_current_win() then
    return selected_rows(session)
  end
  local anchor, cursor = vim.fn.getpos("v"), vim.fn.getpos(".")
  local lines = vim.fn.getregion(anchor, cursor, { type = mode })
  if not session or mode ~= "V" and mode ~= "v" and mode ~= "\22" then return lines end
  local first = anchor[2] < cursor[2] or anchor[2] == cursor[2] and anchor[3] < cursor[3]
  local start = first and anchor or cursor
  local rows = source_rows(session, lines, start[2], mode == "v" and start[3] - 1 or 0, mode == "\22")
  return rows
end

--- Format selected content for a composer and leave a blank line for the response.
---@param lines string[]
---@return string[]
function M.quote_lines(lines)
  local quote = {}
  for _, line in ipairs(lines) do quote[#quote + 1] = line == "" and ">" or "> " .. line end
  vim.list_extend(quote, { "", "" })
  return quote
end

---Own visual selection and copying of native diff gutters for any document view.
---@param session table
---@param options { normalize: boolean }
---@return table
function M.attach_selection(session, options)
  local normalize_gutter = options.normalize
  local owner = { selection = false }
  local group = vim.api.nvim_create_augroup("ForgeGutterSelection" .. session.buffer, { clear = true })
  local prior_clipboard, clipboard_callback
  local previous
  local focused = {}
  local function normalize()
    if vim.api.nvim_get_current_buf() ~= session.buffer then return end
    local row = gutter.normalize(session, owner.selection, previous, not normalize_gutter)
    previous = vim.fn.line(".")
    if session.status ~= "Applied" or session.applying then return end
    local window = vim.api.nvim_get_current_win()
    -- Moving the cursor alone need not invalidate screen rows in windows
    -- without cursorline. Refresh only the bars gaining or losing focus.
    local prior = focused[window]
    if prior == row then return end
    focused[window] = row
    if prior and prior < vim.api.nvim_buf_line_count(session.buffer) then
      vim.api.nvim__redraw({ win = window, range = { prior, prior + 1 }, valid = false, flush = false })
    end
    if row then vim.api.nvim__redraw({ win = window, range = { row, row + 1 }, valid = false, flush = false }) end
  end
  local function clear_selection()
    if not owner.selection then return end
    owner.selection = false
    session.gutter_selection = nil
    if not vim.api.nvim_buf_is_valid(session.buffer) then return end
    vim.api.nvim_buf_call(session.buffer, function()
      local current = vim.fn.maparg("<Space>l", "x", false, true)
      if current.buffer == 1 and current.callback == clipboard_callback then
        pcall(vim.api.nvim_buf_del_keymap, session.buffer, "x", "<Space>l")
        if prior_clipboard and prior_clipboard.buffer == 1 then vim.fn.mapset("x", false, prior_clipboard) end
      end
    end)
    prior_clipboard, clipboard_callback = nil, nil
  end
  function owner.start()
    if owner.closed or session.status ~= "Applied" or session.applying then return end
    clear_selection()
    prior_clipboard = vim.fn.maparg("<Space>l", "x", false, true)
    owner.selection = true
    vim.cmd("normal! V")
    normalize()
    clipboard_callback = function()
      local ok, result = pcall(selected_rows, session)
      if not ok then vim.notify(result, vim.log.levels.ERROR) return end
      vim.fn.setreg("+", result, "V")
      vim.api.nvim_feedkeys(vim.api.nvim_replace_termcodes("<Esc>", true, false, true), "nx", false)
      clear_selection()
    end
    vim.keymap.set("x", "<Space>l", clipboard_callback,
      { buffer = session.buffer, silent = true, desc = "Copy selected source with gutters" })
  end
  vim.api.nvim_create_autocmd("ModeChanged", { group = group, buffer = session.buffer, callback = function()
    local mode = vim.api.nvim_get_mode().mode
    if mode ~= "V" then clear_selection() end
    normalize()
  end })
  vim.api.nvim_create_autocmd("TextYankPost", { group = group, buffer = session.buffer,
    callback = function() yank_source(session, vim.v.event) end })
  vim.api.nvim_create_autocmd({ "CursorMoved", "BufEnter", "WinEnter" }, {
    group = group, buffer = session.buffer, callback = normalize,
  })
  local function leave()
    clear_selection()
    gutter.release_blank(session)
    previous = nil
  end
  vim.api.nvim_create_autocmd({ "BufLeave", "WinLeave" }, { group = group, buffer = session.buffer, callback = leave })
  function owner.close()
    if owner.closed then return end
    owner.closed = true
    leave()
    pcall(vim.api.nvim_del_augroup_by_id, group)
  end
  return owner
end

function M.attach(session, options)
  local normalize_gutter = options.view == "diff" or options.view == "status" or options.view == "review"
  local handler = vim.tbl_extend("force", {
    toggle = function()
      if options.toggle_thread and options.toggle_thread() then return end
      if options.toggle_diff_row and options.toggle_diff_row() then return end
      local notified = false
      require("forge.nodes").toggle_heading(session, vim.api.nvim_get_current_win(), {
        before_toggle = function(identity, opening)
          if options.before_toggle and options.before_toggle(identity, opening) then
            notified = true
            return false
          end
        end,
        on_toggled = function(identity, closed)
          notified = true
          if options.changed then options.changed(identity, closed) end
        end,
      })
      if not notified and options.changed then options.changed() end
    end,
    collapse_parent = function()
      require("forge.nodes").collapse_parent(session, vim.api.nvim_get_current_win())
      if options.changed then options.changed() end
    end,
  }, options.handler or {})
  local diff_filters = handler.toggle_presentation ~= nil or options.view == "diff"
  local prior_clue_disable = vim.b[session.buffer].miniclue_disable
  if diff_filters then
    -- Let the local type filter win immediately over global <leader>t prefixes.
    local clue = package.loaded["mini.clue"]
    if clue and clue.disable_buf_triggers then clue.disable_buf_triggers(session.buffer) end
    vim.b[session.buffer].miniclue_disable = true
    session.diff_filter_controls = true
    for _, filter in ipairs({ "imports", "adds", "deletes", "modified", "comments", "types" }) do
      local name = "toggle_" .. filter
      handler[name] = handler[name] or function() buffer.toggle_diff_filter(session, filter) end
    end
  end
  local owner = { binding = {}, mapping = {}, window = {} }
  local group = vim.api.nvim_create_augroup("ForgeDocumentCommands" .. session.buffer, { clear = true })
  local function resolve_gap(id, gap_id)
    if owner.closed or session.status ~= "Applied" or session.applying then return end
    local relative
    if not id then
      local row = vim.api.nvim_win_get_cursor(0)[1] - 1
      -- A draft annotation can resolve to its preceding source for navigation.
      -- Only rows actually rendered by the source may activate a gap.
      local location = session.decoration_location and session.decoration_location(row)
        or not session.decoration_location and buffer.locate(session, row, 0)
      if not location then return end
      id, relative = location.block, location.position.row
    end
    local node = session.sequence.node[id]
    if not node then return end
    local metadata = node.entry.metadata
    if gap_id then
      for _, gap in ipairs(metadata.gaps or {}) do
        if gap.id == gap_id then relative = gap.row break end
      end
    end
    if relative then return { id = id, metadata = metadata }, relative end
  end
  local keys = options.keymaps
  local gap_open
  if options.expand_gap then
    gap_open = keymaps.gap_open_key("status", "open", keys)
    if not handler.open and gap_open then
      keys = vim.tbl_extend("force", keys or {}, { open = gap_open })
      handler.open = function() end
    end
  end
  local selection = M.attach_selection(session, { normalize = normalize_gutter })
  handler.visual_line_with_gutter = handler.visual_line_with_gutter or selection.start
  handler.help = handler.help or function()
    keymaps.show_bindings_help(owner.binding, "Forge Commands")
  end
  local callbacks = {}
  for _, spec in ipairs(specs.specs) do
    if handler[spec.id] then
      callbacks[spec.id] = function(key)
        if spec.id ~= "close" and spec.id ~= "help"
          and (session.status ~= "Applied" or session.applying) then return end
        local mode = vim.api.nvim_get_mode().mode
        if options.expand_gap and mode == "n" and (spec.id == "toggle" or spec.id == "open" and key == gap_open)
          and not (options.editable and options.editable())
          and require("forge.shared.diff_view").gap(session.buffer, spec.id, resolve_gap, options.expand_gap) then return end
        if spec.id == "open" and mode == "n" and key and (key == "." or vim.keycode(key) == vim.keycode("<CR>"))
          and require("forge.shared.inline_thread").jump(vim.api.nvim_get_current_win()) then return end
        handler[spec.id](mode == "v" or mode == "V" or mode == "\22")
      end
    end
  end
  local bindings = keymaps.bind_commands(session.buffer, "status", specs.specs, callbacks,
    { view = options.view, keymaps = keys, pass_key = true })
  owner.binding, owner.mapping = bindings.binding, bindings.mapping
  function owner.sync_editing()
    if not options.editable or owner.closed then return end
    local editing = options.editable()
    local keep = { sync = true, toggle = true, toggle_types = true,
      toggle_visibility = true, toggle_presentation = true }
    for _, mapping in ipairs(owner.mapping) do
      local active = not editing or keep[mapping.command] == true
      if mapping.active ~= active then
        if active then
          vim.keymap.set(mapping.mode, mapping.key, mapping.callback, { buffer = session.buffer,
            silent = true, nowait = mapping.nowait, desc = mapping.desc })
        else
          local current = vim.fn.maparg(mapping.key, mapping.mode, false, true)
          if current.buffer == 1 and current.callback == mapping.callback then
            vim.api.nvim_buf_del_keymap(session.buffer, mapping.mode, mapping.key)
            if mapping.prior.buffer == 1 then vim.fn.mapset(mapping.mode, false, mapping.prior) end
          end
        end
        mapping.active = active
      end
    end
  end
  local help = vim.iter(owner.binding):find(function(binding) return binding.spec.id == "help" end)
  function owner.release_window(window)
    local previous = owner.window[window]
    if previous and vim.api.nvim_win_is_valid(window) and vim.wo[window].winbar == previous.value then
      vim.wo[window].winbar = previous.winbar
    end
    owner.window[window] = nil
    if window_owner[window] == owner then window_owner[window] = nil end
  end
  local function update_winbar()
    if owner.closed or options.winbar == false then return end
    for window in pairs(owner.window) do
      if not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= session.buffer then owner.release_window(window) end
    end
    for _, window in ipairs(vim.fn.win_findbuf(session.buffer)) do
      if window_owner[window] and window_owner[window] ~= owner then window_owner[window].release_window(window) end
      local previous = owner.window[window]
      if not previous then
        local prior = vim.wo[window].winbar
        for _, attached in pairs(owner.window) do
          if prior == attached.value then prior = attached.winbar break end
        end
        previous = { winbar = prior, value = vim.wo[window].winbar }
        owner.window[window], window_owner[window] = previous, owner
      end
      if vim.wo[window].winbar == previous.value then
        local title, narrow_title = options.title, options.narrow_title
        if type(title) == "function" then title = title() end
        if type(narrow_title) == "function" then narrow_title = narrow_title() end
        local value = keymaps.render_view_winbar(vim.api.nvim_win_get_width(window), title or "", help, nil, nil, narrow_title)
        if value ~= previous.value then
          previous.value = value
          vim.wo[window].winbar = value
        end
      end
    end
  end
  owner.refresh = update_winbar
  vim.api.nvim_create_autocmd({ "BufEnter", "BufWinEnter", "WinEnter", "WinResized" }, { group = group, callback = update_winbar })
  vim.api.nvim_create_autocmd("BufWinLeave", { group = group, buffer = session.buffer,
    callback = function() owner.release_window(vim.api.nvim_get_current_win()) end })
  vim.api.nvim_create_autocmd("WinClosed", { group = group,
    callback = function(event) owner.release_window(tonumber(event.match)) end })
  update_winbar()
  vim.api.nvim_create_autocmd("BufWipeout", { group = group, buffer = session.buffer, callback = function() owner.close() end })
  function owner.close()
    owner.closed = true
    for window in pairs(owner.window) do owner.release_window(window) end
    selection.close()
    pcall(vim.api.nvim_del_augroup_by_id, group)
    if vim.api.nvim_buf_is_valid(session.buffer) then
      vim.api.nvim_buf_call(session.buffer, function()
        for _, mapping in ipairs(owner.mapping) do
          local current = vim.fn.maparg(mapping.key, mapping.mode, false, true)
          if current.buffer == 1 and current.callback == mapping.callback then
            pcall(vim.api.nvim_buf_del_keymap, session.buffer, mapping.mode, mapping.key)
            if mapping.prior.buffer == 1 then vim.fn.mapset(mapping.mode, false, mapping.prior) end
          end
        end
      end)
    end
    owner.mapping = {}
    if diff_filters and vim.api.nvim_buf_is_valid(session.buffer) then
      vim.b[session.buffer].miniclue_disable = prior_clue_disable
      local clue = package.loaded["mini.clue"]
      if clue and clue.ensure_buf_triggers then clue.ensure_buf_triggers(session.buffer) end
    end
  end
  owner.sync_editing()
  return owner
end

return M
