---Run external commands without blocking the editor.
local M = {}

---@class ForgeProcessOptions
---@field cwd? string
---@field input? string
---@field timeout_ms? integer Kill the process and report a failure after this delay.

---@class ForgeProcessResult
---@field code integer Exit code, or -1 when the process did not start or timed out.
---@field stdout string
---@field stderr string
---@field output string Standard output followed by standard error.
---@field timed_out? boolean

---@param stdout string
---@param stderr string
---@return string
local function combine(stdout, stderr)
  if stdout == "" or stderr == "" then return stdout .. stderr end
  return stdout .. (stdout:sub(-1) == "\n" and "" or "\n") .. stderr
end

---Report the result once on the main loop. A command that cannot start reports a failure.
---@param command string[]
---@param options ForgeProcessOptions
---@param callback fun(result: ForgeProcessResult)
function M.run(command, options, callback)
  local completed, timer = false, nil
  ---@param result table
  local function finish(result)
    if completed then return end
    completed = true
    if timer and not timer:is_closing() then
      timer:stop()
      timer:close()
    end
    local stdout, stderr = result.stdout or "", result.stderr or ""
    callback({ code = result.code or 0, stdout = stdout, stderr = stderr, output = combine(stdout, stderr),
      timed_out = result.timed_out })
  end
  local started, process = pcall(vim.system, command, {
    text = true, stdin = options.input, cwd = options.cwd, stdout = true, stderr = true,
  }, vim.schedule_wrap(finish))
  if not started then
    local failure = tostring(process)
    vim.schedule(function() finish({ code = -1, stderr = failure }) end)
    return
  end
  if not options.timeout_ms then return end
  timer = vim.defer_fn(function()
    if completed then return end
    pcall(function() process:kill(15) end)
    finish({ code = -1, timed_out = true,
      stderr = ("%s command timed out after %dms"):format(command[1], options.timeout_ms) })
  end, options.timeout_ms)
end

return M
