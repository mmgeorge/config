local github = require("forge.rpc").github
local M = {}

---@param record ForgeGithubRecoveryRecord?
---@param resource ForgeGithubRecoveryResource
---@return boolean
local function matches(record, resource)
  return type(record) == "table" and record.version == 1 and type(record.capture) == "table"
    and type(record.capture.operation_id) == "string" and record.capture.operation_id ~= ""
    and type(record.capture.actor) == "string" and record.capture.actor ~= ""
    and vim.deep_equal(record.resource, resource) and type(record.state) == "table"
end

---@param intent ForgeGithubReviewCreationRequest
---@param callback fun(record:ForgeGithubRecoveryRecord?, failure:string?, recovery:'previous'|'pending'|nil)
function M.run(intent, callback)
  if intent.resource.repository.hostname ~= require("github.repo_cache").hostname() then
    return callback(nil, "The GitHub host changed. Reopen this document.")
  end
  github.review_mutate({ creation = intent }, function(result, failure)
    if failure then return callback(nil, failure .. ". Inspect recovery before retrying.") end
    if type(result) ~= "table" or not matches(result.record, intent.resource) then
      return callback(nil, "Invalid GitHub operation receipt. Inspect recovery before retrying.")
    end
    local record = result.record
    if result.outcome == "recovery_required" then
      return callback(record, "Resolve the earlier GitHub operation before submitting again.", "previous")
    end
    if result.outcome == "settlement_failed" then
      return callback(record, "GitHub completed but durable settlement failed: " .. result.diagnostic, "pending")
    end
    if result.outcome ~= "submitted" or record.capture.operation ~= intent.mutation.operation then
      return callback(nil, "Unexpected GitHub operation receipt. Inspect recovery before retrying.")
    end
    if record.state.phase == "confirmed" then return callback(record) end
    if record.state.phase == "rejected" then return callback(record, record.state.diagnostic) end
    callback(record, (record.state.diagnostic or "GitHub outcome is unknown") .. ". Captured text remains in durable recovery.",
      "pending")
  end)
end

---@param record ForgeGithubRecoveryRecord
---@param callback fun(record:ForgeGithubRecoveryRecord?, failure:string?)
function M.resolve(record, callback)
  local terminal = record.state.phase == "confirmed" or record.state.phase == "rejected"
    or record.state.phase == "user_linked" or record.state.phase == "user_closed_unknown"
  local choices = terminal and { "Keep retained settlement", "Retry durable settlement" }
    or record.state.phase == "prepared" and { "Keep captured draft", "Close without dispatch" }
    or { "Keep outcome unresolved", "Link an existing remote result", "Close with unknown remote outcome" }
  local options = {}
  local keys = { "k", terminal and "r" or record.state.phase == "prepared" and "c" or "l", "c" }
  for index, label in ipairs(choices) do options[#options + 1] = { key = keys[index], value = label, label = label } end
  local function resolve(decision)
    if record.resource.repository.hostname ~= require("github.repo_cache").hostname() then
      return callback(nil, "The GitHub host changed. Reopen this document.")
    end
    github.recovery_resolve({
      resource = record.resource, operation_id = record.capture.operation_id, decision = decision,
    }, function(resolved, failure)
      if failure then return callback(nil, failure) end
      if not matches(resolved, record.resource) or resolved.capture.operation_id ~= record.capture.operation_id
        or resolved.capture.actor ~= record.capture.actor then
        return callback(nil, "Recovery response does not identify the captured operation")
      end
      callback(resolved)
    end)
  end
  require("forge.infra.choice_popup").open({ title = "Resolve captured GitHub operation", options = options, on_choice = function(choice)
    if not choice or choice == choices[1] then callback(nil, "Recovery remains unresolved") return end
    if choice == "Retry durable settlement" then resolve({ resolution = "retry_settlement" })
    elseif choice == "Link an existing remote result" then
      require("forge.infra.popup_window").input({ prompt = "Remote result numeric ID: " }, function(value)
        local id = tonumber(value)
        if not id or id < 1 or id % 1 ~= 0 then callback(nil, "Recovery remains unresolved") return end
        resolve({ resolution = "link", remote_id = id })
      end)
    else
      resolve({ resolution = choice == "Close without dispatch" and "not_dispatched" or "close_unknown" })
    end
  end })
end

return M
