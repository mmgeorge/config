local keymap_setup = require("forge.shared.keymap_setup")
local winbar = require("forge.shared.winbar")
local specs = require("forge.shared.keymaps")
local buffer = require("forge.buffer")
local document_selection = require("forge.document_selection")

local M = {}
local window_owner = {}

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
  if diff_filters then
    session.diff_filter_controls = true
    for _, filter in ipairs({ "imports", "adds", "deletes", "modified", "comments", "types" }) do
      local name = "toggle_" .. filter
      handler[name] = handler[name] or function()
        if options.filter_source and options.filter_source(name) then return end
        buffer.toggle_diff_filter(session, filter)
      end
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
      local location = buffer.display_location(session, row, 0)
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
    gap_open = keymap_setup.gap_open_key("status", "open", keys)
    if not handler.open and gap_open then
      keys = vim.tbl_extend("force", keys or {}, { open = gap_open })
      handler.open = function() end
    end
  end
  local selection = document_selection.attach_selection(session, { normalize = normalize_gutter })
  handler.visual_line_with_gutter = handler.visual_line_with_gutter or selection.start
  local callbacks = {}
  for _, spec in ipairs(specs.specs) do
    if handler[spec.id] then
      callbacks[spec.id] = function(key)
        if spec.id ~= "close"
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
  local bindings = keymap_setup.bind_commands(session.buffer, "status", specs.specs, callbacks,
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
        local value = winbar.render(vim.api.nvim_win_get_width(window), title or "", nil, nil, narrow_title)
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
  end
  owner.sync_editing()
  return owner
end

return M
