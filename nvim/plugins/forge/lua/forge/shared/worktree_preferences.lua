local M = {}

local function path()
  return vim.fs.joinpath(vim.fn.stdpath("state"), "forge", "worktree", "branch-prefix")
end

---@return string
function M.prefix()
  local file = path()
  if vim.fn.filereadable(file) == 1 then return vim.fn.readfile(file, "", 1)[1] or "" end
  return require("forge.infra.config").options.branch_prefix or ""
end

---@param value string
---@return string? failure
function M.save(value)
  if value:find("[%c%s]") then return "Branch prefixes cannot contain whitespace." end
  local file = path()
  vim.fn.mkdir(vim.fs.dirname(file), "p")
  if vim.fn.writefile({ value }, file) ~= 0 then return "Could not save " .. file end
end

return M
