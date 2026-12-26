---Run Git commands and trace their timing.
local perf = require("forge.infra.perf")
local process = require("forge.infra.process")
local M = {}
local request_id = 0

---@class ForgeGitResult : ForgeProcessResult
---@field ok boolean
---@field output string Trimmed standard output and standard error.

---@param directory? string Neovim's working directory when omitted.
---@param args string[]
---@param callback fun(result: ForgeGitResult)
---@param timeout_ms? integer
function M.run(directory, args, callback, timeout_ms)
  request_id = request_id + 1
  local id, started = request_id, vim.uv.hrtime()
  local command = directory and { "git", "-C", directory } or { "git" }
  vim.list_extend(command, args)
  perf.event("diff", "git.command.start", { request_id = id, command = command })
  process.run(command, { timeout_ms = timeout_ms }, function(result)
    perf.event("diff", "git.command.done", {
      request_id = id, command = command, code = result.code,
      elapsed_ms = math.floor((vim.uv.hrtime() - started) / 1000000),
      stdout_bytes = #result.stdout, stderr_bytes = #result.stderr,
    })
    ---@cast result ForgeGitResult
    result.ok = result.code == 0
    result.output = vim.trim(result.output)
    callback(result)
  end)
end

---Find the repository containing a directory.
---@param directory? string Neovim's working directory when omitted.
---@param callback fun(root?: string, failure?: string)
function M.root(directory, callback)
  M.run(directory, { "rev-parse", "--show-toplevel" }, function(result)
    local root = vim.trim(result.stdout)
    if not result.ok or root == "" then
      callback(nil, result.output ~= "" and result.output or "Not a git repository")
      return
    end
    callback(root)
  end)
end

return M
