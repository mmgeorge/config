local M = {}

-- Keep user settings outside the plugin and Neovim's application-specific folder.
local home = vim.env.XDG_CONFIG_HOME
if not home or home == "" then home = vim.fs.dirname(vim.fn.stdpath("config")) end
M.root = vim.fs.normalize(vim.fn.fnamemodify(vim.fs.joinpath(home, "forge"), ":p"))
M.spell = vim.fs.joinpath(M.root, "spell")

M.settings = vim.fs.joinpath(M.root, "config.toml")

--- Locate the global policy for the editor and host.
---@return string
function M.permission_file()
  return vim.fs.joinpath(M.root, "permissions.toml")
end

--- Locate the policy used before Forge adopted a shared config directory.
---@return string
function M.legacy_permission_file()
  return vim.fs.joinpath(vim.fn.stdpath("config"), "forge", "permissions.json")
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
