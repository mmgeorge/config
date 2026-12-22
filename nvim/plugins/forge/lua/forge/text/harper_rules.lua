local M = {}
local rpc = require("forge.rpc")
local user_config = require("forge.infra.user_config")

--- User rule overrides shared by every project.
M.default_path = user_config.settings

--- Identify a rule name supplied by Harper, never by diagnostic message text.
---@param rule any
---@return boolean
function M.valid_rule(rule)
  return type(rule) == "string" and rule:match("^[A-Za-z][A-Za-z0-9_]*$") ~= nil
end

--- Load global disabled rules when enabled and report configuration errors.
---@param enabled boolean
---@param callback fun(rules?: table<string, boolean>, failure?: string)
function M.load(enabled, callback)
  if not enabled then callback({}) return end
  rpc.harper_settings({ directory = user_config.root }, callback)
end

--- Persist a global rule override after checking for unsaved configuration edits.
---@param rule string
---@param callback fun(failure?: string)
function M.disable(rule, callback)
  if not M.valid_rule(rule) then callback("Harper diagnostic has no valid rule identifier") return end
  local conflict = M.unsaved(vim.fs.normalize(vim.fn.resolve(M.default_path)))
  if conflict then callback(conflict) return end
  rpc.harper_settings({ directory = user_config.root, disable = rule }, function(_, failure)
    if not failure then vim.cmd("checktime") end
    callback(failure)
  end)
end

--- Reject persistence over an editor buffer with unsaved rule changes.
---@param path string
---@return string?
function M.unsaved(path)
  for _, buffer in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_is_loaded(buffer) and vim.bo[buffer].modified
      and vim.fs.normalize(vim.fn.resolve(vim.api.nvim_buf_get_name(buffer))) == path then
      return "Save the modified Harper rules file before disabling a rule: " .. path
    end
  end
end

return M
