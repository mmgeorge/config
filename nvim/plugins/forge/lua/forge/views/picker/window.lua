local PickerWindow = {}

local highlights = require("forge.infra.highlights")
local popup_window = require("forge.infra.popup_window")
local picker_layout = require("forge.views.picker.layout")

-- Blank border cells preserve the footer and float geometry.
local picker_border = { "─", "─", "─", " ", " ", " ", " ", " " }

local function position(bounds, width, height, placement)
  if placement == "center" then
    return {
      row = bounds.top + math.max(0, math.floor((bounds.height - height - 2) / 2)),
      col = bounds.left + math.max(0, math.floor((bounds.width - width - 2) / 2)),
    }
  end
  -- Let the bottom border use the host's status line, leaving the command line clear.
  local bottom = math.min(bounds.bottom + 1, vim.o.lines - vim.o.cmdheight)
  return { row = math.max(bounds.top, bottom - height - 2), col = bounds.left }
end

---@param host table
---@param width integer
---@param height integer
---@param title string|table
---@param origin ForgePopupOrigin
---@param placement? "center"|"bottom"
---@return integer, integer
function PickerWindow.open(host, width, height, title, origin, placement)
  -- GitHub commands can open a picker before the main Forge plugin loads.
  if vim.tbl_isempty(vim.api.nvim_get_hl(0, { name = "ForgePickerSelected", create = false })) then
    highlights.setup()
  end
  local bounds = picker_layout.host_bounds(host.window_list)
  local anchor = position(bounds, width, height, placement)
  return popup_window.open({
    relative = "editor",
    row = anchor.row,
    col = anchor.col,
    width = width,
    height = height,
    border = picker_border,
    title = title,
    title_pos = "left",
    filetype = "ForgePicker",
    winfixbuf = true,
    focusable = true,
    enter = false,
    origin = origin,
    wrap = false,
    zindex = 90,
  })
end

---@param win integer
---@param host table
---@param width integer
---@param height integer
---@param title string|table
---@param footer string?
---@param placement? "center"|"bottom"
function PickerWindow.resize(win, host, width, height, title, footer, placement)
  if not vim.api.nvim_win_is_valid(win) then return end
  local bounds = picker_layout.host_bounds(host.window_list)
  local anchor = position(bounds, width, height, placement)
  local config = vim.api.nvim_win_get_config(win)
  config.row = anchor.row
  config.col = anchor.col
  config.width = width
  config.height = height
  config.title = title
  config.title_pos = "left"
  config.footer = footer and { { " " .. footer .. " ", "ForgePickerHint" } } or ""
  config.footer_pos = "left"
  vim.api.nvim_win_set_config(win, config)
end

---Place an editor over the rows a picker reserved for it.
---@param parent_win integer
---@param first_row integer?
---@param height integer
---@return {row: number, col: number, width: integer, height: integer}
function PickerWindow.editor_position(parent_win, first_row, height)
  local parent = vim.api.nvim_win_get_config(parent_win)
  return {
    row = (tonumber(parent.row) or 0) + (first_row or 1),
    col = (tonumber(parent.col) or 0) + 2,
    width = math.max(20, parent.width - 4),
    height = height,
  }
end

---@param win integer
---@param parent_win integer
---@param first_row integer?
---@param height integer
function PickerWindow.resize_editor(win, parent_win, first_row, height)
  if not (vim.api.nvim_win_is_valid(win) and vim.api.nvim_win_is_valid(parent_win)) then return end
  vim.api.nvim_win_set_config(win, vim.tbl_extend("force", vim.api.nvim_win_get_config(win),
    PickerWindow.editor_position(parent_win, first_row, height)))
end

return PickerWindow
