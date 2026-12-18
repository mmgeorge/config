local notifications = require("forge.infra.notifications")

local M = {}

-- Independent files let concurrent editors update different flags without
-- overwriting one another's selections.
---@param collection string
---@param identity string
---@return string
function M.path(collection, identity)
  return vim.fs.joinpath(vim.fn.stdpath("state"), "forge", collection, vim.fn.sha256(identity))
end

---@param path string
---@param flag "pinned"|"archived"|"unread"|"disabled"|"enabled"
---@param enabled boolean
---@return boolean
function M.set(path, flag, enabled)
  local file = path .. "." .. flag
  local ok, failure = pcall(function()
    if enabled then
      vim.fn.mkdir(vim.fs.dirname(file), "p")
      assert(vim.fn.writefile({}, file) == 0, "Could not write " .. file)
    else
      local removed, reason, code = vim.uv.fs_unlink(file)
      if not removed and code ~= "ENOENT" then error(reason) end
    end
  end)
  if not ok then notifications.error("Cannot update " .. flag .. " marker: " .. tostring(failure), "Forge") end
  return ok
end

return M
