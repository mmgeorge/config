local M = {}

-- Keep user settings outside the plugin and Neovim's application-specific folder.
local home = vim.env.XDG_CONFIG_HOME
if not home or home == "" then home = vim.fs.dirname(vim.fn.stdpath("config")) end
M.root = vim.fs.normalize(vim.fn.fnamemodify(vim.fs.joinpath(home, "forge"), ":p"))
M.spell = vim.fs.joinpath(M.root, "spell")

--- Select the existing policy before the host creates a new default document.
---@return string
function M.permission_file()
  local current = vim.fs.joinpath(M.root, "permissions.json")
  local _, _, code = vim.uv.fs_stat(current)
  if code ~= "ENOENT" then return current end
  local previous = vim.fs.joinpath(vim.fn.stdpath("config"), "forge", "permissions.json")
  local _, _, previous_code = vim.uv.fs_stat(previous)
  -- Let the host report inaccessible policies instead of resetting their rules.
  if previous_code ~= "ENOENT" then return previous end
  return current
end

--- Create only Forge's own spelling directory on the first write.
---@param path string
---@param default_path string
---@return string? failure
function M.prepare_spell_file(path, default_path)
  if path ~= default_path then return end
  local ok, result = pcall(vim.fn.mkdir, M.spell, "p")
  if not ok then return tostring(result) end
  if result == 0 and vim.fn.isdirectory(M.spell) == 0 then
    return "Cannot create spelling directory " .. M.spell
  end
end

return M
