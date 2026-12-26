local rpc = require("forge.rpc")
local M = {}
local notifications = require("forge.infra.notifications")
local perf = require("forge.infra.perf")

---@class ForgeGitWriteResult
---@field ok boolean
---@field code integer
---@field output string
---@field operation_id integer?

---@class ForgeGitOutputStream
---@field sequence integer Sequence expected in the next chunk.
---@field text string Every byte received.
---@field pending string Text after the last complete line.
---@field last_carriage? boolean

---Append one chunk and get the complete lines it finished.
---@param stream ForgeGitOutputStream
---@param chunk ForgeRepoWriteProgress
---@return string?
local function take_lines(stream, chunk)
  if chunk.sequence ~= stream.sequence then error("Git progress stream sequence differs from admitted order") end
  stream.sequence = stream.sequence + 1
  local bytes = vim.base64.decode(chunk.bytes)
  stream.text = stream.text .. bytes
  local visible = bytes
  if stream.last_carriage and visible:sub(1, 1) == "\n" then visible = visible:sub(2) end
  stream.last_carriage = bytes:sub(-1) == "\r"
  stream.pending = stream.pending .. visible:gsub("\r\n", "\n"):gsub("\r", "\n")
  local last = stream.pending:match("^.*()\n")
  if not last then return end
  local lines = stream.pending:sub(1, last)
  stream.pending = stream.pending:sub(last + 1)
  return lines
end

---@param outcome ForgeRepoWriteReceipt?
---@param failure string?
---@return integer code
---@return string[] diagnostic
local function read_receipt(outcome, failure)
  if not failure and (type(outcome) ~= "table" or type(outcome.target) ~= "table" or #outcome.target == 0) then
    failure = "Git write returned no verifiable target receipt"
  end
  local diagnostic, code = {}, 0
  if failure then diagnostic[1], code = failure, 1 end
  if not outcome then return code, diagnostic end
  if outcome.success == false then code = 1 end
  for _, target in ipairs(outcome.target or {}) do
    if target.completion ~= "completed" then code = target.exit_code or 1 end
    if target.diagnostic then diagnostic[#diagnostic + 1] = target.diagnostic end
  end
  if outcome.settlement_diagnostic then diagnostic[#diagnostic + 1] = outcome.settlement_diagnostic end
  return code, diagnostic
end

---@param operation_id integer
local function cancel(operation_id)
  rpc.repository_write({ operation = "cancel", operation_id = operation_id }, function(_, failure)
    if failure then notifications.error("Git cancellation failed: " .. failure) end
  end)
end

---Run one Git write and cancel it if its progress cannot be shown.
---@param workspace string
---@param action ForgeRepoWriteAction
---@param callback fun(result: ForgeGitWriteResult)
---@param progress? fun(text: string)
---@param trace_id? string Correlates the Git write with the initiating action.
function M.execute(workspace, action, callback, progress, trace_id)
  local started = perf.now()
  trace_id = trace_id or ("git-write:%s:%s"):format(vim.fn.getpid(), started)
  local function record(event, fields)
    perf.event("diff", "git.write." .. event, vim.tbl_extend("force", {
      request_id = trace_id, operation = action.kind, elapsed_ms = perf.elapsed_ms(started),
    }, fields or {}))
  end
  local streams = {
    stdout = { sequence = 0, text = "", pending = "" },
    stderr = { sequence = 0, text = "", pending = "" },
  }
  local progress_failure
  local function finish(outcome, failure)
    local code, diagnostic = read_receipt(outcome, failure or progress_failure)
    for _, stream in pairs(streams) do
      if progress and stream.pending ~= "" then
        local rendered, render_error = pcall(progress, stream.pending)
        if not rendered then
          diagnostic[#diagnostic + 1] = "Git progress presentation failed: " .. tostring(render_error)
          code = 1
        end
      end
    end
    local operation_id = outcome and outcome.operation_id
    record("complete", { operation_id = operation_id, code = code,
      source_bytes = #streams.stdout.text, result_bytes = #streams.stderr.text })
    local output = streams.stdout.text .. streams.stderr.text
    if #diagnostic > 0 then output = output .. (#output > 0 and "\n" or "") .. table.concat(diagnostic, "\n") end
    callback({ ok = code == 0, code = code, output = output, operation_id = operation_id })
  end
  record("start")
  rpc.repository_write({ operation = "run", workspace = workspace, action = action }, finish, function(chunk)
    if progress_failure then return end
    local shown, failure = pcall(function()
      local lines = take_lines(streams[chunk.stream], chunk)
      if lines and progress then progress(lines) end
    end)
    if shown then return end
    progress_failure = "Git progress failed: " .. tostring(failure)
    record("cancel", { operation_id = chunk.operation_id })
    cancel(chunk.operation_id)
  end)
end

return M
