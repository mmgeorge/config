local control_keys = require("forge.shared.command_specs").controls
local M = {}
---@type boolean? Suppresses repository refresh while a popup returns to its origin.
M.restoring_origin = nil

local view_group = vim.api.nvim_create_augroup("ForgePopupView", { clear = false })

---@class ForgePopupOrigin
---@field win integer
---@field mode string
---@field append? {buffer: integer, row: integer, tick: integer}

---@class ForgePopupWindowOptions
---@field parent_win? integer
---@field relative? "editor"|"win"|"cursor"
---@field win? integer
---@field row? integer
---@field col? integer
---@field bufpos? integer[] Zero-based buffer position in the parent window.
---@field width integer
---@field height integer
---@field title? string|table
---@field title_pos? "left"|"center"|"right"
---@field footer? string[][]
---@field filetype? string
---@field focusable? boolean
---@field enter? boolean
---@field origin? ForgePopupOrigin
---@field border? string|string[]
---@field cursorline? boolean
---@field wrap? boolean
---@field linebreak? boolean
---@field winfixbuf? boolean
---@field zindex? integer

---@type table<integer, ForgePopupOrigin>
local origin_by_window = {}

---@return ForgePopupOrigin
function M.capture_origin()
  local origin = {
    win = vim.api.nvim_get_current_win(),
    mode = vim.fn.mode(1),
  }
  if origin.mode:sub(1, 1) == "i" then
    local cursor = vim.api.nvim_win_get_cursor(origin.win)
    if cursor[2] == #vim.api.nvim_get_current_line() then
      origin.append = { buffer = vim.api.nvim_get_current_buf(), row = cursor[1], tick = vim.b.changedtick }
    end
  end
  vim.cmd("stopinsert")
  return origin
end

---True while a popup returns focus to an origin where Insert mode continues. A view that leaves
---Insert mode whenever focus enters it, such as the Harness transcript and composer, keeps it then:
---the keys the user typed after the popup's submit key are already queued as text for the origin,
---and a `:stopinsert` on the way there would turn them into Normal-mode commands.
---@type boolean?
M.returning_to_insert = nil

---@param origin ForgePopupOrigin?
---@return boolean
local function continues_insert(origin)
  return origin ~= nil and origin.mode:sub(1, 1) == "i" and vim.api.nvim_get_mode().mode:sub(1, 1) == "i"
    and vim.api.nvim_win_is_valid(origin.win)
end

---@param action fun()
local function while_returning_to_insert(action)
  local previous = M.returning_to_insert
  M.returning_to_insert = true
  local ok, failure = pcall(action)
  M.returning_to_insert = previous
  if not ok then error(failure, 0) end
end

---Return to the window and mode a popup interrupted.
---
---A popup often closes from one of its own Insert-mode mappings, such as the submit key of its
---input. `:startinsert` does nothing while Insert mode is active, and `:stopinsert` ends it once the
---mapping returns, so returning to an Insert-mode origin from Insert mode only moves to its window;
---Insert mode then continues there, and the keys typed after the submit key are text in it.
---@param origin ForgePopupOrigin?
function M.restore_origin(origin)
  if not origin then return end
  if continues_insert(origin) then
    while_returning_to_insert(function() vim.api.nvim_set_current_win(origin.win) end)
    return
  end
  vim.cmd("stopinsert")
  if not vim.api.nvim_win_is_valid(origin.win) then return end
  vim.api.nvim_set_current_win(origin.win)
  if origin.mode:sub(1, 1) == "i" then
    -- Normal mode clamps an insertion point at EOL onto the last character.
    local append = origin.append
    local at_end = append and append.buffer == vim.api.nvim_get_current_buf()
      and append.row == vim.fn.line(".") and append.tick == vim.b.changedtick
    vim.cmd(at_end and "startinsert!" or "startinsert")
  elseif origin.mode:sub(1, 1) == "R" then
    vim.cmd("startreplace")
  elseif origin.mode == "v" or origin.mode == "V" or origin.mode == "\22" then
    vim.cmd("normal! gv")
  end
end

---@param win integer
---@param buf integer
function M.clamp_view(win, buf)
  if not (vim.api.nvim_win_is_valid(win) and vim.api.nvim_buf_is_valid(buf)) then return end
  local line_count = vim.api.nvim_buf_line_count(buf)
  local height = vim.api.nvim_win_get_height(win)
  local maximum_topline = math.max(1, line_count - height + 1)
  local view = vim.api.nvim_win_call(win, vim.fn.winsaveview)
  if view.topline <= maximum_topline then return end
  view.topline = maximum_topline
  vim.api.nvim_win_call(win, function() vim.fn.winrestview(view) end)
end

---@param parent_win integer?
---@param width integer
---@param height integer
---@return integer, integer
function M.center(parent_win, width, height)
  if parent_win then
    local parent_width = vim.api.nvim_win_get_width(parent_win)
    local parent_height = vim.api.nvim_win_get_height(parent_win)
    return math.max(0, math.floor((parent_height - height) / 2)),
      math.max(0, math.floor((parent_width - width) / 2))
  end
  return math.max(0, math.floor((vim.o.lines - height) / 2)),
    math.max(0, math.floor((vim.o.columns - width) / 2))
end

---@param options ForgePopupWindowOptions
---@return integer, integer
function M.open(options)
  local origin = options.origin or M.capture_origin()
  if options.origin then vim.cmd("stopinsert") end
  local buf = vim.api.nvim_create_buf(false, true)
  vim.bo[buf].buftype = "nofile"
  vim.bo[buf].bufhidden = "wipe"
  vim.bo[buf].swapfile = false
  vim.bo[buf].filetype = options.filetype or "ForgePopup"
  local centered_row, centered_col = M.center(options.parent_win, options.width, options.height)
  local relative = options.relative or (options.parent_win and "win" or "editor")
  local window_config = {
    relative = relative,
    bufpos = options.bufpos,
    row = options.row or (relative == "cursor" and 1 or centered_row),
    col = options.col or (relative == "cursor" and 0 or centered_col),
    width = options.width,
    height = options.height,
    style = "minimal",
    border = options.border or "rounded",
    footer = options.footer,
    focusable = options.focusable ~= false,
    zindex = options.zindex or 80,
  }
  if options.title then
    window_config.title = type(options.title) == "table" and options.title or (" " .. options.title .. " ")
    window_config.title_pos = options.title_pos or "center"
  end
  if relative == "win" then window_config.win = options.win or options.parent_win end
  local popup_win = vim.api.nvim_open_win(buf, false, window_config)
  vim.wo[popup_win].winfixbuf = options.winfixbuf == true
  origin_by_window[popup_win] = origin
  vim.wo[popup_win].cursorline = options.cursorline == true
  vim.wo[popup_win].wrap = options.wrap == true
  vim.wo[popup_win].linebreak = options.linebreak == true
  vim.wo[popup_win].number = false
  vim.wo[popup_win].relativenumber = false
  vim.wo[popup_win].signcolumn = "no"
  vim.wo[popup_win].scrolloff = 0
  vim.wo[popup_win].sidescrolloff = 0
  vim.wo[popup_win].winbar = ""
  vim.api.nvim_create_autocmd({ "CursorMoved", "WinScrolled" }, {
    group = view_group,
    buffer = buf,
    callback = function() M.clamp_view(popup_win, buf) end,
    desc = "Keep Forge popup content inside its rendered lines",
  })
  vim.api.nvim_create_autocmd("WinClosed", {
    group = view_group,
    pattern = tostring(popup_win),
    once = true,
    callback = function()
      local closed_origin = origin_by_window[popup_win]
      origin_by_window[popup_win] = nil
      if closed_origin then vim.schedule(function() M.restore_origin(closed_origin) end) end
    end,
    desc = "Restore the window and mode that opened a Forge popup",
  })
  if options.enter ~= false then vim.api.nvim_set_current_win(popup_win) end
  return buf, popup_win
end

---Close a popup and, unless `restore` is false, return to its origin. Closing the popup first
---enters whichever window Neovim picks, so a return to Insert mode covers that entry as well.
---@param win integer?
---@param restore? boolean
function M.close(win, restore)
  if not win then return end
  local origin = origin_by_window[win]
  origin_by_window[win] = nil
  local previous = M.restoring_origin
  M.restoring_origin = true
  local ok, failure = pcall(function()
    local function close_and_restore()
      if vim.api.nvim_win_is_valid(win) then vim.api.nvim_win_close(win, true) end
      if restore ~= false then M.restore_origin(origin) end
    end
    if restore ~= false and continues_insert(origin) then while_returning_to_insert(close_and_restore)
    else close_and_restore() end
  end)
  M.restoring_origin = previous
  if not ok then error(failure) end
end

---@generic T
---@param item_list T[]
---@param options table
---@param callback fun(item: T?, index: integer?)
function M.select(item_list, options, callback)
  local origin = M.capture_origin()
  vim.ui.select(item_list, options, function(item, index)
    M.restore_origin(origin)
    callback(item, index)
  end)
end

---@param options table
---@param callback fun(value: string?)
function M.input(options, callback)
  local origin = M.capture_origin()
  vim.ui.input(options, function(value)
    M.restore_origin(origin)
    callback(value)
  end)
end

---@class ForgeIncrementalInputOptions
---@field title string
---@field default string
---@field on_change? fun(value: string)
---@field confirm_keys? string[] Additional keys that confirm the input.

--- Preview single-line input without modifying its originating document.
---@param options ForgeIncrementalInputOptions
---@param callback fun(value: string?)
function M.incremental_input(options, callback)
  local buf, win = M.open({ title = options.title, width = math.min(60, vim.o.columns - 4), height = 1,
    filetype = "ForgeRenameInput", wrap = false })
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, { options.default })
  vim.api.nvim_win_set_cursor(win, { 1, #options.default })
  local finished = false
  local function finish(value)
    if finished then return end
    finished = true
    M.close(win)
    callback(value)
  end
  local on_change = options.on_change
  if on_change then
    vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI" }, { buffer = buf, callback = function()
      if not finished then on_change(vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] or "") end
    end })
  end
  vim.api.nvim_create_autocmd("BufWipeout", { buffer = buf, once = true, callback = function()
    if not finished then finished = true callback(nil) end
  end })
  local function confirm() finish(vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] or "") end
  vim.keymap.set({ "n", "i" }, control_keys.confirm, confirm, { buffer = buf, desc = "Confirm" })
  for _, key in ipairs(options.confirm_keys or {}) do
    vim.keymap.set({ "n", "i" }, key, confirm, { buffer = buf, desc = "Confirm" })
  end
  vim.keymap.set({ "n", "i" }, control_keys.escape, function() finish(nil) end, { buffer = buf, desc = "Cancel" })
  vim.keymap.set({ "n", "i" }, control_keys.cancel, function() finish(nil) end, { buffer = buf, desc = "Cancel" })
  vim.cmd("startinsert!")
end

---@param win integer
---@param parent_win integer?
---@param width integer
---@param height integer
function M.resize(win, parent_win, width, height)
  local row, col = M.center(parent_win, width, height)
  local window_config = vim.api.nvim_win_get_config(win)
  window_config.row = row
  window_config.col = col
  window_config.width = width
  window_config.height = height
  vim.api.nvim_win_set_config(win, window_config)
end

---@param win integer
---@param hidden boolean
---@param base? string
function M.set_cursor_hidden(win, hidden, base)
  if not hidden and base ~= nil then
    vim.wo[win].winhighlight = base
    return
  end
  local highlight_list = vim.split(base or vim.wo[win].winhighlight, ",", { plain = true, trimempty = true })
  highlight_list = vim.tbl_filter(function(entry)
    if hidden then return not vim.startswith(entry, "Cursor:") end
    return entry ~= "Cursor:ForgeHiddenCursor"
  end, highlight_list)
  if hidden then highlight_list[#highlight_list + 1] = "Cursor:ForgeHiddenCursor" end
  vim.wo[win].winhighlight = table.concat(highlight_list, ",")
end

---@param win integer
---@param focusable boolean
function M.set_focusable(win, focusable)
  local window_config = vim.api.nvim_win_get_config(win)
  window_config.focusable = focusable
  vim.api.nvim_win_set_config(win, window_config)
end

---@param win integer
---@param title string
function M.set_title(win, title)
  local window_config = vim.api.nvim_win_get_config(win)
  window_config.title = " " .. title .. " "
  vim.api.nvim_win_set_config(win, window_config)
end

return M
