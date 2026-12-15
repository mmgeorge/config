local PickerWindow = {}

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
  local bounds = picker_layout.host_bounds(host.window_list)
  local anchor = position(bounds, width, height, placement)
  local buffer, window = popup_window.open({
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
  for _, host_window in ipairs(host.window_list) do
    if vim.api.nvim_win_is_valid(host_window) then
      local filetype = vim.bo[vim.api.nvim_win_get_buf(host_window)].filetype
      if filetype == "ForgeHarness" or filetype == "ForgeHarnessInput" then
        vim.api.nvim_win_call(window, function()
          vim.opt_local.winhighlight:append({ ForgePickerSelected = "ForgeHarnessPickerSelected" })
        end)
        break
      end
    end
  end
  return buffer, window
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

return PickerWindow
