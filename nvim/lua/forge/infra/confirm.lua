local M = {}
local popup_window = require("forge.infra.popup_window")

--- Open the centered yes/no dialog. Leaving the dialog cancels exactly once.
---@param lines string[]
---@param on_yes fun()
---@param on_no? fun()
---@param options? {title?: string, min_width?: integer, origin?: ForgePopupOrigin}
---@return integer buffer
function M.open(lines, on_yes, on_no, options)
  options = options or {}
  local body = vim.list_extend({}, lines)
  body[#body + 1] = ""
  body[#body + 1] = "  [y] yes    [n] no"
  local width = options.min_width or 32
  for _, line in ipairs(body) do width = math.max(width, vim.fn.strdisplaywidth(line) + 4) end
  local origin = options.origin or popup_window.capture_origin()
  local parent = vim.api.nvim_win_is_valid(origin.win) and vim.api.nvim_win_get_config(origin.win)
  local zindex = parent and parent.zindex and math.max(80, parent.zindex + 1) or nil
  local buffer, window = popup_window.open({ relative = "editor", width = math.min(width, vim.o.columns - 4),
    height = math.min(#body, vim.o.lines - 4), wrap = true,
    title = options.title or "Confirm", filetype = "ForgeConfirm", origin = origin, zindex = zindex })
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, body)
  vim.bo[buffer].modifiable = false
  local finished = false
  local function finish(accepted)
    if finished then return end
    finished = true
    popup_window.close(window)
    if accepted then on_yes() elseif on_no then on_no() end
  end
  vim.keymap.set("n", "y", function() finish(true) end, { buffer = buffer, nowait = true, silent = true })
  for _, key in ipairs({ "n", "q", "<Esc>" }) do
    vim.keymap.set("n", key, function() finish(false) end, { buffer = buffer, nowait = true, silent = true })
  end
  vim.api.nvim_create_autocmd("BufLeave", { buffer = buffer, once = true, callback = function() finish(false) end })
  return buffer
end

return M
