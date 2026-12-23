local M = {}

---@type fun(receipt: string)?
local receive_worktree

local function address(pane)
  return vim.fs.joinpath(vim.fn.stdpath("state"), "forge", "panes", tostring(pane))
end

---Publish the existing Neovim socket, not a second RPC listener.
function M.register()
  local pane = vim.env.WEZTERM_PANE
  if not pane or not pane:match("^%d+$") or vim.v.servername == "" or vim.env.SSH_CONNECTION then return end
  local path = address(pane)
  local pid = tostring(vim.fn.getpid())
  vim.fn.mkdir(vim.fs.dirname(path), "p", 448)
  if vim.fn.writefile({ pid, vim.v.servername }, path) ~= 0 then
    vim.notify("Cannot register editor in pane " .. pane, vim.log.levels.ERROR)
    return
  end
  vim.api.nvim_create_autocmd("VimLeavePre", {
    once = true, callback = function()
      if vim.fn.filereadable(path) == 1 and vim.fn.readfile(path)[1] == pid then vim.uv.fs_unlink(path) end
    end,
  })
end

---@param pane integer
---@return integer?, string?
function M.lookup(pane)
  if pane == tonumber(vim.env.WEZTERM_PANE) then return vim.fn.getpid(), vim.v.servername end
  local path = address(pane)
  if vim.fn.filereadable(path) ~= 1 then return nil end
  local lines = vim.fn.readfile(path)
  local pid = tonumber(lines[1])
  if pid and pid > 0 and lines[2] and vim.uv.kill(pid, 0) == 0 then return pid, lines[2] end
end

--- Register the editor action that accepts a delivered worktree prompt.
---@param receive fun(receipt: string)
function M.receive_worktree_with(receive)
  receive_worktree = receive
end

--- Forward a worktree receipt to the configured editor action.
---@param receipt string
function M.receive_worktree_prompt(receipt)
  assert(receive_worktree, "Forge worktree prompt handling is unavailable")(receipt)
end

---@param pane integer
---@param receipt string
---@return integer? channel
function M.deliver(pane, receipt)
  local pid, socket = M.lookup(pane)
  assert(pid and socket, "No registered Neovim for this pane. Restart the destination editor to enable issue actions.")
  if pid == vim.fn.getpid() then
    M.receive_worktree_prompt(receipt)
    return
  end
  local channel = vim.fn.sockconnect("pipe", socket, { rpc = true })
  assert(channel > 0, "Cannot reach the worktree editor")
  local sent = vim.rpcnotify(channel, "nvim_exec_lua", [[
    local pane, pid, receipt = ...
    if tonumber(vim.env.WEZTERM_PANE) ~= pane or vim.fn.getpid() ~= pid then return end
    require("lazy").load({plugins={"forge-local"}})
    require("forge.infra.pane_editor").receive_worktree_prompt(receipt)
  ]], { pane, pid, receipt })
  if sent == 0 then
    vim.fn.chanclose(channel)
    error("Could not deliver the worktree prompt")
  end
  return channel
end

return M
