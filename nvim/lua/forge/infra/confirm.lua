local M = {}
local popup_window = require("forge.infra.popup_window")
local keys = require("forge.shared.command_specs").confirm
local namespace = vim.api.nvim_create_namespace("ForgeConfirm")

---@class ForgeConfirmOptions
---@field title? string
---@field min_width? integer
---@field origin? ForgePopupOrigin
---@field yes_label? string
---@field no_label? string
---@field on_cancel? fun() Override the negative action for dismissal without an answer.
---@field extra? {key:string, label:string, callback:fun()}
---@field highlights? table<integer, string> Highlight groups by one-based line number.

---Build the same footer actions for a standalone dialog or a page in a longer picker.
---@param on_yes fun()
---@param on_no fun()?
---@param options ForgeConfirmOptions
---@return {key:string, label:string, callback?:fun(), show_hint:boolean, pin_hint:boolean}[]
function M.actions(on_yes, on_no, options)
  local actions = {}
  local function add(key, label, callback)
    actions[#actions + 1] = { key = key, label = label, callback = callback, show_hint = true, pin_hint = true }
  end
  add(keys.yes, options.yes_label or "yes", on_yes)
  local extra = options.extra
  if extra then add(extra.key, extra.label, extra.callback) end
  add(keys.no, options.no_label or "cancel", on_no)
  return actions
end

---Show scrollable details and resolve one footer action or cancel on leaving.
---@param lines string[]
---@param on_yes fun()
---@param on_no? fun()
---@param options? ForgeConfirmOptions
---@return integer buffer
function M.open(lines, on_yes, on_no, options)
  options = options or {}
  local title = options.title or "Confirm"
  local cancel = options.on_cancel or on_no
  local actions = M.actions(on_yes, on_no, options)
  local hints, shortcuts = {}, {}
  for index, action in ipairs(actions) do
    hints[index] = action.key .. " " .. action.label
    shortcuts[index] = action.key
  end
  local footer = " " .. table.concat(hints, "  ") .. " "
  local available = math.max(1, vim.o.columns - 4)
  local width = math.max(options.min_width or 32, vim.fn.strdisplaywidth(title) + 4, vim.fn.strdisplaywidth(footer))
  local body = lines
  if vim.fn.strdisplaywidth(footer) > available then
    body = vim.list_extend(vim.list_extend({}, lines), hints)
    footer = " " .. table.concat(shortcuts, "  ") .. " "
  end
  for _, line in ipairs(body) do width = math.max(width, vim.fn.strdisplaywidth(line) + 4) end
  width = math.min(width, available)
  local height = 0
  for _, line in ipairs(body) do height = height + math.max(1, math.ceil(vim.fn.strdisplaywidth(line) / width)) end
  local origin = options.origin or popup_window.capture_origin()
  local parent = vim.api.nvim_win_is_valid(origin.win) and vim.api.nvim_win_get_config(origin.win)
  local zindex = parent and parent.zindex and math.max(80, parent.zindex + 1) or nil
  local buffer, window = popup_window.open({ relative = "editor", width = width,
    height = math.max(1, math.min(height, vim.o.lines - 4)), wrap = true,
    title = title, footer = { { footer, "ForgePickerHint" } }, filetype = "ForgeConfirm", origin = origin, zindex = zindex })
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, body)
  for row, group in pairs(options.highlights or {}) do
    vim.api.nvim_buf_set_extmark(buffer, namespace, row - 1, 0, { end_col = #body[row], hl_group = group })
  end
  vim.bo[buffer].modifiable = false
  local finished = false
  local function finish(callback)
    if finished then return end
    finished = true
    popup_window.close(window)
    if callback then callback() end
  end
  local function bind(key, label, callback)
    vim.keymap.set("n", key, function() finish(callback) end, { buffer = buffer, nowait = true, silent = true, desc = label })
  end
  for _, action in ipairs(actions) do bind(action.key, action.label, action.callback) end
  for _, key in ipairs(keys.dismiss) do bind(key, "Cancel", cancel) end
  vim.api.nvim_create_autocmd("BufLeave", { buffer = buffer, once = true, callback = function() finish(cancel) end })
  return buffer
end

return M
