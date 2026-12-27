local notifications = require("forge.infra.notifications")
local rpc = require("forge.rpc")

local M = {}

---@param report ForgePruneReport
local function show_report(report)
  local messages = {}
  local partial = report.current_failure ~= nil or report.removed_objects == nil
    or #report.skipped_versions > 0 or #report.version_failures > 0
  if #report.removed_versions > 0 then
    messages[#messages + 1] = "Removed history versions " .. table.concat(report.removed_versions, ", ") .. "."
  end
  if report.current_failure then
    messages[#messages + 1] = "Could not prune current history. " .. report.current_failure
  elseif report.removed_objects == nil then
    messages[#messages + 1] = "Current history is in use. Object cleanup was deferred."
  elseif report.removed_objects > 0 then
    local count = report.removed_objects
    messages[#messages + 1] = ("Removed %d %s."):format(count, count == 1 and "object" or "objects")
  end
  if #report.skipped_versions > 0 then
    messages[#messages + 1] = "History versions still in use: " .. table.concat(report.skipped_versions, ", ") .. "."
  end
  for _, failure in ipairs(report.version_failures) do
    messages[#messages + 1] = ("Could not prune history v%d. %s"):format(failure.version, failure.message)
  end
  local message = #messages > 0 and table.concat(messages, "\n") or "No unused history to prune."
  if partial then
    notifications.warn(message, "ForgePrune")
  else
    vim.api.nvim_echo({ { message } }, true, {})
  end
end

---Reclaim unused Harness history and report work that could not run.
function M.prune()
  rpc.history_prune({}, function(report, failure)
    if failure then
      notifications.error("History pruning failed. " .. failure, "ForgePrune")
      return
    end
    if not report then
      notifications.error("Forge returned no history pruning report.", "ForgePrune")
      return
    end
    show_report(report)
  end)
end

return M
