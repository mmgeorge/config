local notifications = require("forge.infra.notifications")
local rpc = require("forge.rpc")
local M = {}

--- Generate a branch name for the supplied worktree context.
---@param workspace string
---@param prompt string
---@param ready fun(name:string)
---@param restore? fun()
function M.request(workspace, prompt, ready, restore)
  local id = "forge-worktree-name-" .. vim.uv.hrtime()
  local notice = notifications.progress(id, "ForgeHarness", function() return "Naming worktree…" end)
  local function named(reply, reason)
    notice.finish()
    notifications.withdraw(id)
    if reason or not reply or type(reply.message) ~= "string" or not reply.message:match("^[a-z][a-z0-9]*%-[a-z][a-z0-9]*$") then
      if restore then restore() end
      notifications.error(reason or "Utility did not return a two-word branch name.", "ForgeHarness")
      return
    end
    ready(reply.message)
  end
  require("forge.integrations.background_settings").utility_config(function() return true end, function(config, reason)
    if not config then named(nil, reason) return end
    rpc.repository_generation({
      operation = "worktree_branch", workspace = workspace, generation = config, prompt = prompt,
    }, named)
  end, workspace)
end

return M
