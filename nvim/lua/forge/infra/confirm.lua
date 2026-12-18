local M = {}
local popup_window = require("forge.infra.popup_window")

--- Open the centered yes/no dialog. Leaving the dialog cancels exactly once.
---@param lines string[]
---@param on_yes fun()
---@param on_no? fun()
---@param options? {title?: string, min_width?: integer, origin?: ForgePopupOrigin, yes_label?:string, extra?:{key:string, label:string, callback:fun()}}
---@return integer buffer
function M.open(lines, on_yes, on_no, options)
  options = options or {}
  local body = vim.list_extend({}, lines)
  body[#body + 1] = ""
  local extra = options.extra
  local prefix = extra and ("  [%s] %s  "):format(extra.key, extra.label) or ""
  body[#body + 1] = prefix .. "  [y] " .. (options.yes_label or "yes") .. "    [n] no"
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
  local function finish(callback)
    if finished then return end
    finished = true
    popup_window.close(window)
    if callback then callback() end
  end
  local function bind(key, callback)
    vim.keymap.set("n", key, function() finish(callback) end, { buffer = buffer, nowait = true, silent = true })
  end
  if extra then bind(extra.key, extra.callback) end
  bind("y", on_yes)
  for _, key in ipairs({ "n", "q", "<Esc>" }) do
    bind(key, on_no)
  end
  vim.api.nvim_create_autocmd("BufLeave", { buffer = buffer, once = true, callback = function() finish(on_no) end })
  return buffer
end

return M
