local popup = require("forge.infra.popup_window")
local filter = require("forge.views.picker.filter")
local markers = require("forge.views.picker.markers")
local keymaps = require("forge.shared.keymaps")
local specs = require("forge.shared.command_specs").view_specs.input_picker
local namespace = vim.api.nvim_create_namespace("ForgeInputPicker")

---@class ForgeInputChoice
---@field value string
---@field pin_id? string Stable identity when spelling can vary.
---@field label string
---@field detail? string
---@field search_text? string

---@class ForgeInputPickerOptions
---@field subtype "multi_select"|"single_select"|"text"
---@field multiline? boolean Allow a text value to span multiple lines.
---@field title string
---@field pin_scope string Local pin collection shared by related pickers.
---@field position {row: integer, column: integer, width?: integer} Zero-based value position in the current buffer.
---@field selected string[]
---@field apply fun(values: string[])
---@field items? ForgeInputChoice[]
---@field pending? boolean
---@field start_in_normal? boolean

---@class ForgeInputPicker
---@field options ForgeInputPickerOptions
---@field buffer integer
---@field window integer
---@field selection table<string, boolean>
---@field pin_directory string
---@field pinned table<string, boolean>
---@field items ForgeInputChoice[]
---@field matches ForgeInputChoice[]
---@field index integer
---@field first integer
---@field query? string
---@field message? string
---@field capacity integer
---@field above? integer
local InputPicker = {}
InputPicker.__index = InputPicker

local function hint(id)
  return keymaps.view_keys_for("input_picker", id)[1] or ""
end

---@param options ForgeInputPickerOptions
---@return ForgeInputPicker
function InputPicker.open(options)
  local multi = options.subtype == "multi_select"
  local text = options.subtype == "text"
  assert(multi or text or options.subtype == "single_select", "InputPicker requires a subtype")
  local position = options.position
  local screen = vim.fn.screenpos(0, position.row + 1, position.column + 1)
  local width = math.max(1, math.min(position.width or (text and 72 or 44), vim.o.columns - 2))
  local bottom = vim.o.lines - vim.o.cmdheight
  local below = bottom - screen.row
  local above = screen.row - 1
  local height = text and 1 or math.max(3, math.min(10, math.max(above, below) - 2))
  local initial = text and vim.split(options.selected[1] or "", "\n", { plain = true }) or {}
  if text and options.multiline then
    height = math.max(1, math.min(#initial, math.max(above, below) - 2))
  end
  local flipped = below < height + 2
  local row = flipped and math.max(0, above - height - 2) or screen.row
  local buffer, window = popup.open({
    relative = "editor", row = row, col = math.max(0, math.min(screen.col - 1, vim.o.columns - width - 2)),
    width = width, height = height, title = options.title, title_pos = "left",
    filetype = "ForgeInputPicker", winfixbuf = true, zindex = 95,
  })
  local self = setmetatable({ options = options, buffer = buffer, window = window,
    pin_directory = markers.path("input-picker", options.pin_scope), pinned = {},
    selection = {}, items = {}, matches = {}, index = 1, first = 1,
    capacity = height, above = flipped and above or nil }, InputPicker)
  -- The picker owns Insert-mode Enter. A deferred completion fallback can
  -- otherwise run after the following Apply mapping has closed this buffer.
  vim.b[buffer].completion = false
  vim.b[buffer].miniclue_disable = true
  for _, value in ipairs(options.selected) do self.selection[value] = true end
  local primary = multi and (hint("apply") .. " Apply") or (hint("choose") .. " Select")
  local footer = (multi and hint("choose") .. " Toggle   " or "") .. primary .. "   " .. hint("cancel") .. " Cancel"
  for _, label in ipairs({ footer, primary .. "  " .. hint("help") .. " Help", primary, hint("help") .. " Help" }) do
    if vim.fn.strdisplaywidth(label) + 2 <= width then
      vim.api.nvim_win_set_config(window, { footer = " " .. label .. " " })
      break
    end
  end
  local function cancel() popup.close(window) end
  local function search() vim.cmd("startinsert!") end
  local function choose() self:choose() end
  local actions = { choose = choose, cancel = cancel, close = cancel }
  if text then
    vim.api.nvim_buf_set_lines(buffer, 0, -1, false, initial)
    actions.apply = choose
  else
    actions.toggle_pin = function() self:toggle_pin() end
    actions.search = search
    actions.previous = function() self:move(-1) end
    actions.next = function() self:move(1) end
    actions.up, actions.down = actions.previous, actions.next
    if multi then actions.apply = function() self:apply() end end
    vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI", "TextChangedP" }, {
      buffer = buffer, callback = function() self:render() end,
    })
    self:set_items(options.items or {}, options.pending and "" or nil)
    if options.pending then
      vim.defer_fn(function()
        if self.message == "" and vim.api.nvim_win_is_valid(window) then
          self.message = "Loading choices…"
          self:render()
        end
      end, 120)
    end
  end
  local bindings, help
  actions.help = function()
    help = keymaps.show_bindings_help(bindings.binding, options.title, { zindex = 100 })
  end
  bindings = keymaps.bind_commands(buffer, "input_picker", specs, actions)
  vim.api.nvim_create_autocmd("WinLeave", {
    buffer = buffer, callback = vim.schedule_wrap(function()
      if vim.api.nvim_get_current_win() == window or help and vim.api.nvim_win_is_valid(help) then return end
      if vim.api.nvim_win_is_valid(window) then popup.close(window, false) end
    end),
  })
  if not options.start_in_normal then search() end
  return self
end

---@param items ForgeInputChoice[]
---@param message? string
function InputPicker:set_items(items, message)
  if not vim.api.nvim_win_is_valid(self.window) then return end
  self.items, self.message, self.query = items, message, nil
  -- Read the small set of pins once per delivery, without probing disk for each branch or user.
  local files = vim.fn.isdirectory(self.pin_directory) == 1 and vim.fn.readdir(self.pin_directory) or {}
  self.pinned = {}
  if #files > 0 then
    local present = {}
    for _, file in ipairs(files) do present[file] = true end
    for _, item in ipairs(items) do
      self.pinned[item.value] = present[vim.fn.sha256(item.pin_id or item.value) .. ".pinned"]
    end
  end
  local height = math.min(self.capacity, math.max(3, #items + 2))
  vim.api.nvim_win_set_config(self.window, {
    height = height, relative = self.above and "editor" or nil,
    row = self.above and math.max(0, self.above - height - 2) or nil,
    col = self.above and vim.api.nvim_win_get_config(self.window).col or nil,
  })
  self:render()
end

function InputPicker:toggle_pin()
  self:render()
  local item = self.matches[self.index]
  if not item then return end
  local path = vim.fs.joinpath(self.pin_directory, vim.fn.sha256(item.pin_id or item.value))
  local enabled = not self.pinned[item.value]
  if not markers.set(path, "pinned", enabled) then return end
  self.pinned[item.value] = enabled
  self.query = nil
  self:render(item.value)
end

---@param focus? string Keep the same option active when its pin changes.
function InputPicker:render(focus)
  local query = vim.api.nvim_buf_get_lines(self.buffer, 0, 1, false)[1]
  if self.query ~= query then
    self.query, self.index, self.first = query, 1, 1
    -- Preserve fuzzy ranking within each group and the original order for Apply.
    local pinned, others = {}, {}
    for _, item in ipairs(filter.apply(self.items, query)) do
      local group = self.pinned[item.value] and pinned or others
      group[#group + 1] = item
    end
    self.matches = vim.list_extend(pinned, others)
    if focus then
      for index, item in ipairs(self.matches) do
        if item.value == focus then self.index = index break end
      end
    end
  end
  local count = vim.api.nvim_win_get_height(self.window) - 2
  self.first = math.max(1, math.min(self.index, math.max(self.first, self.index - count + 1)))
  local lines = { { { string.rep("─", vim.api.nvim_win_get_width(self.window)), "FloatBorder" } } }
  for index = self.first, math.min(#self.matches, self.first + count - 1) do
    local item = self.matches[index]
    local selected, active = self.selection[item.value], self.index == index
    local mark = self.options.subtype == "multi_select" and (selected and "[x] " or "[ ] ") or (selected and "✓ " or "  ")
    lines[#lines + 1] = {
      { active and "› " or "  ", "Special" }, { mark, selected and "String" or "Comment" },
      { self.pinned[item.value] and " " or "  ", "Special" },
      { item.label, active and "PmenuSel" or "NormalFloat" }, { item.detail and "  " .. item.detail or "", "Comment" },
    }
  end
  if #self.matches == 0 then lines[2] = { { "  " .. (self.message or "No matches"), "Comment" } } end
  vim.api.nvim_buf_clear_namespace(self.buffer, namespace, 0, -1)
  vim.api.nvim_buf_set_extmark(self.buffer, namespace, 0, 0, {
    virt_text = { { "⌕  ", "Special" } }, virt_text_pos = "inline", right_gravity = false,
    virt_lines = lines, virt_lines_leftcol = true,
  })
end

function InputPicker:move(delta)
  self:render()
  self.index = math.max(1, math.min(#self.matches, self.index + delta))
  self:render()
end

function InputPicker:choose()
  if self.options.subtype == "text" and self.options.multiline then
    return self:apply({ table.concat(vim.api.nvim_buf_get_lines(self.buffer, 0, -1, false), "\n") })
  end
  if vim.api.nvim_buf_line_count(self.buffer) ~= 1 then
    vim.api.nvim_echo({ { "Enter one line of text", "WarningMsg" } }, false, {})
    return
  end
  if self.options.subtype == "text" then
    self:apply({ vim.api.nvim_get_current_line() })
    return
  end
  self:render()
  local item = self.matches[self.index]
  if not item then return end
  if self.options.subtype == "single_select" then
    self:apply({ item.value })
  else
    self.selection[item.value] = not self.selection[item.value]
    self:render()
  end
end

---@param values? string[]
function InputPicker:apply(values)
  if not values then
    values = {}
    for _, item in ipairs(self.items) do
      if self.selection[item.value] then values[#values + 1] = item.value end
    end
  end
  popup.close(self.window)
  self.options.apply(values)
end

return InputPicker
