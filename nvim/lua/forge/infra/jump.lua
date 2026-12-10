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

---Link a different window back to its source. Neovim's jumplist is window-local.
---@param window integer
---@param origin ForgeJumpOrigin
function M.link(window, origin)
  if origin.window == window then return end
  local buffer = vim.api.nvim_win_get_buf(window)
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

return M
