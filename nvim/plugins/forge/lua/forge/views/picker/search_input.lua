local PickerSearchInput = {}

local popup_window = require("forge.infra.popup_window")
local picker_window = require("forge.views.picker.window")

local namespace = vim.api.nvim_create_namespace("ForgePickerSearchInput")

---@param buf integer
local function render_prompt(buf)
  vim.api.nvim_buf_clear_namespace(buf, namespace, 0, -1)
  vim.api.nvim_buf_set_extmark(buf, namespace, 0, 0, {
    virt_text = { { "> ", "ForgePickerKey" } },
    virt_text_pos = "inline",
    right_gravity = false,
  })
end

---@param parent_win integer
---@param frame table
---@param text string
---@param origin ForgePopupOrigin
---@param on_change fun(text: string)
---@return integer, integer
function PickerSearchInput.open(parent_win, frame, text, origin, on_change)
  local position = picker_window.editor_position(parent_win, frame.search_start, 1)
  local buf, win = popup_window.open(vim.tbl_extend("error", position, {
    relative = "editor",
    title = "",
    border = "none",
    filetype = "ForgePickerSearch",
    winfixbuf = true,
    wrap = false,
    zindex = 91,
    origin = origin,
  }))
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, { text })
  render_prompt(buf)
  vim.api.nvim_win_set_cursor(win, { 1, #text })
  vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI" }, {
    buffer = buf,
    callback = function()
      if not vim.api.nvim_buf_is_valid(buf) then return end
      render_prompt(buf)
      on_change(vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] or "")
    end,
    desc = "Filter shared picker options from the search editor",
  })
  return buf, win
end

---@param win integer
---@param parent_win integer
---@param frame table
function PickerSearchInput.resize(win, parent_win, frame)
  picker_window.resize_editor(win, parent_win, frame.search_start, 1)
end

---@param buf integer
---@return string
function PickerSearchInput.text(buf)
  if not (buf and vim.api.nvim_buf_is_valid(buf)) then return "" end
  return vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] or ""
end

return PickerSearchInput
