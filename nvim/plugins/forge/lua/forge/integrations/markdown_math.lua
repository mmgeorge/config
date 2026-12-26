--- Optional access to the installed Markdown math converter.
local M = {}

--- Get the optional converter command without loading the Markdown UI plugin.
---@return string[]?
function M.host_command()
  local ok, dependency = pcall(require, "markdown_math.dependency")
  if not ok or type(dependency) ~= "table" or type(dependency.host_command) ~= "function" then return nil end
  return dependency.host_command()
end

return M
