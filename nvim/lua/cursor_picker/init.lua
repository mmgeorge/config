local M = {}

---Install code actions only in modes where the buffer has not claimed the key.
---@param buffer integer
---@param key string
function M.bind_code_actions(buffer, key)
  vim.api.nvim_buf_call(buffer, function()
    for _, mode in ipairs({ "n", "x" }) do
      if vim.fn.maparg(key, mode, false, true).buffer ~= 1 then
        vim.keymap.set(mode, key, vim.lsp.buf.code_action,
          { buffer = buffer, silent = true, desc = "Code actions" })
      end
    end
  end)
end

local defaults = {
  width = 56, -- columns including both borders
  shortcuts = "rhneai",
  keymaps = {
    previous = { "s", "<Up>" },
    next = { "t", "<Down>" },
    confirm = "<CR>",
    cancel = "<Esc>",
  },
}
local config = defaults
local native_select = vim.ui.select

---@class CursorPickerItem
---@field label string
---@field source? string

---@param binding string|string[]
---@return string[]
local function binding_keys(binding)
  return type(binding) == "string" and { binding } or binding
end

---Assign remaining shortcuts in display order, leaving q unmapped.
---@param rows CursorPickerItem[]
---@return string[]
local function shortcuts(rows)
  local used = { q = true }
  for _, binding in pairs(config.keymaps) do
    for _, key in ipairs(binding_keys(binding)) do used[vim.keycode(key)] = true end
  end
  local dictionary_index
  if not used.a then
    for index, row in ipairs(rows) do
      if row.label:match('^Add ".+" to the global dictionary$') then
        dictionary_index = index
        used.a = true
        break
      end
    end
  end
  local count = #rows - (dictionary_index and 1 or 0)
  local keys = {}
  local letters = config.shortcuts .. "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"
  for key in letters:gmatch("[a-zA-Z]") do
    if #keys == count then break end
    if not used[key] then
      used[key] = true
      keys[#keys + 1] = key
    end
  end
  if dictionary_index and #keys == count then table.insert(keys, dictionary_index, "a") end
  return keys
end

---@param rows CursorPickerItem[]
---@param width integer
---@param keys string[]
local function layout(rows, width, keys)
  local wrap = require("forge.render.display_text").wrap
  local tool_width = 0
  for _, row in ipairs(rows) do
    tool_width = math.max(tool_width, vim.fn.strdisplaywidth(row.source or ""))
  end
  local tool_start = width - 1 - tool_width
  local wrap_width = tool_width > 0 and tool_start - 2 or tool_start
  local indent = "    "
  if wrap_width < #indent + 2 then return end

  local lines, ranges = {}, {}
  for index, row in ipairs(rows) do
    local first = #lines + 1
    local prefix = " " .. keys[index] .. "  "
    vim.list_extend(lines, wrap(row.label, wrap_width, prefix, indent))
    local action_end = #lines[first]
    local spans = { { first = 1, last = 2, group = "ForgePickerKey" } }
    if row.source and row.source ~= "" then
      local padding = tool_start - vim.fn.strdisplaywidth(lines[first])
      local padded = lines[first] .. string.rep(" ", padding)
      lines[first] = padded .. row.source
      spans[2] = { first = #padded, last = #lines[first], group = "ForgePickerHint" }
    end
    ranges[index] = { first = first, last = #lines, spans = spans, action_end = action_end }
  end
  return {
    lines = lines, primary_range = ranges, section_line = {}, content_range = {},
    selected_index = 1, highlight_selected_text = false, action_start = #indent,
  }
end

---Return false when the full list needs a scrolling picker.
---@param title string
---@param rows CursorPickerItem[]
---@param on_choice fun(index?: integer)
---@return boolean
function M.open(title, rows, on_choice)
  local keys = shortcuts(rows)
  if #rows == 0 or #keys < #rows then return false end
  local width = math.min(config.width, vim.o.columns) - 2
  local frame = layout(rows, width, keys)
  if not frame then return false end
  local height = #frame.lines + 2
  local cursor = vim.api.nvim_win_get_cursor(0)
  local position = vim.fn.screenpos(0, cursor[1], cursor[2] + 1)
  local upward = position.row > height
  if not upward and position.row + height > vim.o.lines - vim.o.cmdheight then return false end
  local outer_width = width + 2
  local column = 1
  if position.col + outer_width > vim.o.columns then
    column = position.col > outer_width and -outer_width or vim.o.columns - outer_width - position.col + 1
  end

  local popup = require("forge.infra.popup_window")
  local previous_cursor = vim.o.guicursor
  local buffer, window = popup.open({
    title = { { " " .. title .. " ", "ForgePickerSection" } },
    title_pos = "center",
    relative = "cursor",
    row = upward and -height or 1,
    col = column,
    width = width,
    height = #frame.lines,
    filetype = "CursorPicker",
  })
  local renderer = require("forge.views.picker.render")
  local function render_selection()
    local range = frame.primary_range[frame.selected_index]
    frame.content_span_list = {}
    for line = range.first, range.last do
      local last = line == range.first and range.action_end or #frame.lines[line]
      if last > frame.action_start then
        table.insert(frame.content_span_list, {
          line = line, first = frame.action_start, last = last, group = "ForgeHarnessPickerSelected",
        })
      end
    end
    renderer.apply(buffer, frame)
    vim.api.nvim_win_set_cursor(window, { range.first, 0 })
  end
  local function move(delta)
    frame.selected_index = (frame.selected_index - 1 + delta) % #rows + 1
    render_selection()
  end
  render_selection()
  local finished = false
  local hidden_cursor = "n:block-ForgeHiddenCursor"
  local function restore_cursor()
    -- An empty guicursor stops styling without telling the terminal to show the cursor.
    if vim.o.guicursor == hidden_cursor then
      vim.o.guicursor = previous_cursor ~= "" and previous_cursor or "a:block-Cursor"
    end
  end
  local function choose(index)
    if finished then return end
    finished = true
    restore_cursor()
    popup.close(window)
    on_choice(index)
  end
  local function cancel() choose(nil) end
  local mapping = { buffer = buffer, nowait = true, silent = true }
  for index, key in ipairs(keys) do
    vim.keymap.set("n", key, function() choose(index) end, mapping)
  end
  local function bind(binding, callback)
    for _, key in ipairs(binding_keys(binding)) do vim.keymap.set("n", key, callback, mapping) end
  end
  bind(config.keymaps.previous, function() move(-1) end)
  bind(config.keymaps.next, function() move(1) end)
  bind(config.keymaps.confirm, function() choose(frame.selected_index) end)
  bind(config.keymaps.cancel, cancel)
  vim.api.nvim_create_autocmd("BufLeave", { buffer = buffer, once = true, callback = cancel })
  vim.api.nvim_create_autocmd("WinClosed", {
    pattern = tostring(window), once = true,
    callback = function() if not finished then restore_cursor() end end,
  })
  vim.o.guicursor = hidden_cursor
  return true
end

---@alias CursorPickerBinding string|string[]
---@param settings? {width?: integer, shortcuts?: string, keymaps?: {previous?: CursorPickerBinding, next?: CursorPickerBinding, confirm?: CursorPickerBinding, cancel?: CursorPickerBinding}}
function M.setup(settings)
  config = vim.tbl_deep_extend("force", defaults, settings or {})
  -- Neovim routes all interactive code actions through this UI extension point.
  ---@diagnostic disable-next-line: duplicate-set-field
  vim.ui.select = function(items, options, on_choice)
    if not options or options.kind ~= "codeaction" then
      return native_select(items, options, on_choice)
    end

    local rows = {}
    for index, item in ipairs(items) do
      local client = vim.lsp.get_client_by_id(item.ctx.client_id)
      rows[index] = {
        label = item.action.title .. (item.action.disabled and " (disabled)" or ""),
        source = client and client.name,
      }
    end
    local function choose(index)
      on_choice(items[index], index)
    end
    if not M.open("Code actions", rows, choose) then
      return native_select(items, options, on_choice)
    end
  end
end

return M
