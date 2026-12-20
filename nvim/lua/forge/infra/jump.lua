local control_keys = require("forge.shared.command_specs").controls
local M = {}

---@class ForgeJumpOrigin
---@field window integer
---@field buffer integer
---@field cursor integer[]
---@field changedtick integer

---@class ForgeJumpHistory
---@field buffer integer
---@field origins ForgeJumpOrigin[]

---Save the departure in the source window's native jumplist.
---@param window integer
---@return ForgeJumpOrigin
function M.push(window)
  local buffer = vim.api.nvim_win_get_buf(window)
  local origin = {
    window = window,
    buffer = buffer,
    cursor = vim.api.nvim_win_get_cursor(window),
    changedtick = vim.api.nvim_buf_get_changedtick(buffer),
  }
  vim.api.nvim_win_call(window, function() vim.cmd("normal! m'") end)
  return origin
end

---Link a destination buffer or window back to its source.
---@param window integer
---@param origin ForgeJumpOrigin
function M.link(window, origin)
  local buffer = vim.api.nvim_win_get_buf(window)
  if origin.window == window and origin.buffer == buffer then return end
  ---@type ForgeJumpHistory?
  local history = vim.w[window].forge_jump_history
  if not history or history.buffer ~= buffer then history = { buffer = buffer, origins = {} } end
  history.origins[#history.origins + 1] = origin
  vim.w[window].forge_jump_history = history
end

---@param window integer
---@return boolean
function M.back(window)
  ---@type ForgeJumpHistory?
  local history = vim.w[window].forge_jump_history
  if not history or history.buffer ~= vim.api.nvim_win_get_buf(window) then return false end
  while #history.origins > 0 do
    local origin = table.remove(history.origins)
    if origin.window == window and vim.api.nvim_buf_is_valid(origin.buffer) then
      vim.api.nvim_win_set_buf(window, origin.buffer)
    end
    if vim.api.nvim_win_is_valid(origin.window) and vim.api.nvim_win_get_buf(origin.window) == origin.buffer then
      vim.w[window].forge_jump_history = history
      vim.api.nvim_set_current_win(origin.window)
      -- A refreshed view has already relocated its cursor. Do not restore an obsolete row.
      if vim.api.nvim_buf_get_changedtick(origin.buffer) == origin.changedtick then
        vim.api.nvim_win_set_cursor(origin.window, origin.cursor)
      end
      return true
    end
  end
  vim.w[window].forge_jump_history = nil
  return false
end

---Use the normal older-jump command without recursively invoking view mappings.
function M.native_back()
  vim.cmd.normal({ args = { vim.v.count1 .. vim.keycode("<C-o>") }, bang = true })
end

local function bind_return()
  local buffer = vim.api.nvim_get_current_buf()
  local previous = vim.fn.maparg(control_keys.return_to_view, "n", false, true)
  if previous.desc == "Return to the Forge view" then return end
  local function restore()
    if vim.fn.maparg(control_keys.return_to_view, "n", false, true).desc ~= "Return to the Forge view" then return end
    vim.keymap.del("n", control_keys.return_to_view, { buffer = buffer })
    if previous.buffer == 1 then vim.fn.mapset("n", false, previous) end
  end
  local hidden = vim.api.nvim_create_autocmd("BufHidden", {
    buffer = buffer, once = true, callback = restore,
  })
  vim.keymap.set("n", control_keys.return_to_view, function()
    local window = vim.api.nvim_get_current_win()
    local other = vim.iter(vim.fn.win_findbuf(buffer)):any(function(candidate)
      local history = vim.w[candidate].forge_jump_history
      return candidate ~= window and history and history.buffer == buffer and #history.origins > 0
    end)
    if not other then
      vim.api.nvim_del_autocmd(hidden)
      restore()
    end
    if not M.back(window) then M.native_back() end
  end, { buffer = buffer, desc = "Return to the Forge view" })
end

local function place_cursor(line, column)
  line = math.max(1, math.min(line, vim.api.nvim_buf_line_count(0)))
  local text = vim.api.nvim_buf_get_lines(0, line - 1, line, true)[1]
  column = math.max(0, math.min(column, #text))
  while column > 0 and column < #text and text:byte(column + 1) >= 128 and text:byte(column + 1) < 192 do
    column = column - 1
  end
  vim.api.nvim_win_set_cursor(0, { line, column })
end

---Open a working file at the closest available line and UTF-8 byte position.
---@param path string
---@param line integer One-based line.
---@param column integer Zero-based byte column.
---@param layout? "current"|"split"|"vsplit"|"tab"
---@param window? integer
function M.open_file(path, line, column, layout, window)
  if vim.fn.filereadable(path) ~= 1 then
    require("forge.infra.notifications").warn("Source file is no longer available: " .. path, "Forge")
    return
  end
  window = window or vim.api.nvim_get_current_win()
  local command = ({ current = "edit", split = "split", vsplit = "vsplit", tab = "tabedit" })[layout or "tab"]
  assert(command, "invalid file opening layout")
  local origin = M.push(window)
  local function open()
    vim.api.nvim_cmd({ cmd = command, args = { path }, mods = { keepjumps = true },
      magic = { file = false, bar = false } }, {})
    local destination = vim.api.nvim_get_current_win()
    M.link(destination, origin)
    bind_return()
    place_cursor(line, column)
    return destination
  end
  if window == vim.api.nvim_get_current_win() then return open() end
  vim.api.nvim_set_current_win(vim.api.nvim_win_call(window, open))
end

return M
