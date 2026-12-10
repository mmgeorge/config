local M = {}
local client = require("forge.client")
local width = require("forge.width")

---@class ForgeHarnessOpenDestination
---@field tab integer
---@field window integer
---@field buffer integer

---@class ForgeHarnessOpenAttempt
---@field destination ForgeHarnessOpenDestination
---@field expected_id? string
---@field startup? ForgeHarnessStartupTrace
---@field render_window? integer
---@field saved_focus? { exchange_id: string, stream_id: string }
---@field owns_destination? ForgeHarnessOpenCurrent
---@field live fun(result: table)
---@field saved? ForgeHarnessSavedOpening
---@field failed fun(message: string)
---@field abandoned? fun()

---@alias ForgeHarnessOpenCurrent fun(): boolean
---@alias ForgeHarnessOpenSettled fun()
---@alias ForgeHarnessSavedOpening fun(result: ForgeSavedTranscript, current: ForgeHarnessOpenCurrent, settle: ForgeHarnessOpenSettled)

---@type table<integer, ForgeHarnessOpenAttempt>
local attempt_by_window = {}

---@param destination ForgeHarnessOpenDestination
---@return boolean
function M.is_displayed(destination)
  return vim.api.nvim_tabpage_is_valid(destination.tab)
    and vim.api.nvim_win_is_valid(destination.window)
    and vim.api.nvim_win_get_tabpage(destination.window) == destination.tab
    and vim.api.nvim_win_get_buf(destination.window) == destination.buffer
end

---@param attempt ForgeHarnessOpenAttempt
---@param initialize boolean
function M.open(attempt, initialize)
  local destination = attempt.destination
  local previous = attempt_by_window[destination.window]
  attempt_by_window[destination.window] = attempt
  if previous and previous.abandoned then previous.abandoned() end
  -- A launch can advance the generation asynchronously before the initial request has a host.
  -- The client delivers that first reply from its admitted transport. Subsequent detail reads and
  -- rendering belong to the generation captured there.
  local generation = client.host_is_accepting() and client.host_get_generation() or nil
  local function current()
    if attempt_by_window[destination.window] == attempt and M.is_displayed(destination)
      and (not attempt.owns_destination or attempt.owns_destination())
      and (not generation or generation == client.host_get_generation()) then return true end
    if attempt_by_window[destination.window] == attempt then
      attempt_by_window[destination.window] = nil
      if attempt.abandoned then attempt.abandoned() end
    end
    return false
  end
  local function finish(callback, ...)
    attempt_by_window[destination.window] = nil
    callback(...)
  end
  local function receive(result, failure, detail)
    if not current() then return end
    generation = client.host_get_generation()
    if not failure then
      if not (result and result.session and result.session.id
        and (not attempt.expected_id or result.session.id == attempt.expected_id)) then
        finish(attempt.failed, "Harness returned a different session than requested")
        return
      end
      finish(attempt.live, result)
      return
    end
    local conflict = detail and detail.code == "session_lease_conflict" and detail.data
    local target = type(conflict) == "table" and conflict.session_id
    if not attempt.saved or type(target) ~= "string" or target == ""
      or (attempt.expected_id and target ~= attempt.expected_id) then
      finish(attempt.failed, failure)
      return
    end
    if attempt.startup then attempt.startup.mark("lease_conflict") end
    local render_window = attempt.render_window
    if not render_window or not vim.api.nvim_win_is_valid(render_window) then render_window = destination.window end
    client.request({ session_id = target, method = "session.transcript.get", params = {
      width = width.capture(render_window),
      focus = attempt.saved_focus,
    } }, function(saved, read_failure)
      if not current() then return end
      if read_failure then
        finish(attempt.failed, read_failure)
      elseif not (saved and saved.session and saved.session.id == target) then
        finish(attempt.failed, "Harness returned a different saved session than requested")
      else
        attempt.saved(saved, current, function() finish(function() end) end)
      end
    end)
  end
  if initialize then
    client.session_initialize(receive, attempt.expected_id and { session_id = attempt.expected_id } or nil, attempt.startup)
  else
    local id = assert(attempt.expected_id)
    client.request({ method = "session.resume", session_id = id, params = { session_id = id } }, receive)
  end
end

---@param destination ForgeHarnessOpenDestination
function M.invalidate(destination)
  local attempt = attempt_by_window[destination.window]
  if attempt and attempt.destination.buffer == destination.buffer then
    attempt_by_window[destination.window] = nil
    if attempt.abandoned then attempt.abandoned() end
  end
end

return M
