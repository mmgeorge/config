--- Optional access to the installed Markdown math converter.
local M = {}

--- Get the optional converter command without loading the Markdown UI plugin.
---@return string[]?
function M.host_command()
  local ok, dependency = pcall(require, "markdown_math.dependency")
  if not ok or type(dependency) ~= "table" or type(dependency.host_command) ~= "function" then return nil end
  return dependency.host_command()
end

---@param name "blocks"|"display_handler"
---@return table? module the `markdown_math` submodule, or nil when the editor does not provide it
function M.module(name)
  local ok, module = pcall(require, "markdown_math." .. name)
  if ok and type(module) == "table" then return module end
  return nil
end

---@return boolean
function M.available()
  return M.module("display_handler") ~= nil
end

return M
