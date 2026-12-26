local PickerInput = {}

local popup_window = require("forge.infra.popup_window")
local input_gutter = require("forge.shared.input_gutter")
local picker_window = require("forge.views.picker.window")

---@param window integer
---@param asking boolean
function PickerInput.set_asking(window, asking)
  input_gutter.apply(window, asking and "ForgePickerChosen" or "ForgeHarnessPrompt")
end

---@param frame table
---@return integer
local function input_height(frame)
  return math.max(3, math.min(6, frame.input_height or 3))
end

---@param parent_win integer
---@param frame table
---@param text string
---@param origin ForgePopupOrigin
---@return integer, integer
function PickerInput.open(parent_win, frame, text, origin)
  local position = picker_window.editor_position(parent_win, frame.input_start, input_height(frame))
  local buf, win = popup_window.open(vim.tbl_extend("error", position, {
    relative = "editor",
    title = "",
    border = "none",
    filetype = "ForgePickerInput",
    winfixbuf = true,
    wrap = true,
    linebreak = true,
    zindex = 91,
    origin = origin,
  }))
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, vim.split(text or "", "\n", { plain = true }))
  PickerInput.set_asking(win, frame.asking == true)
  return buf, win
end

---@param win integer
---@param parent_win integer
---@param frame table
function PickerInput.resize(win, parent_win, frame)
  picker_window.resize_editor(win, parent_win, frame.input_start, input_height(frame))
end

---@param buf integer
---@return string
function PickerInput.text(buf)
  if not (buf and vim.api.nvim_buf_is_valid(buf)) then return "" end
  return vim.trim(table.concat(vim.api.nvim_buf_get_lines(buf, 0, -1, false), "\n"))
end

return PickerInput
