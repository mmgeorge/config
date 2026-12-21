local rpc = require("forge.rpc")
local M = {}
local client = require("forge.client")
local notifications = require("forge.infra.notifications")

---Resolve the same saved Utility selection as commit generation, including its provider.
---@param current fun(): boolean
---@param callback fun(generation?: ForgeTextGenerationConfig, failure?: string)
---@param workspace? string
function M.utility_config(current, callback, workspace)
  local settings = require("forge.integrations.commit_settings")
  settings.request(nil, nil, function(snapshot, failure)
    if not current() then return end
    if not snapshot then callback(nil, failure) return end
    local ok, selection = pcall(settings.selection, snapshot)
    if not ok then callback(nil, tostring(selection)) return end
    client.generation_config(callback, selection)
  end, { workspace = workspace })
end

---Discard an automatic result if Stop or undo removed its prompt.
---@param state ForgeHarnessPresentationState
---@param exchange_id? string
function M.forget_opening(state, exchange_id)
  if exchange_id and state.rename_request and state.rename_request.opening_exchange_id == exchange_id then
    state.rename_request = nil
  end
end

---@param state ForgeHarnessPresentationState
---@param name string
---@param opening_exchange_id? string Only automatic names belong to the opening exchange.
---@param refresh fun()
function M.rename(state, name, opening_exchange_id, refresh)
  local active = state.session
  if not active or not active.id then
    notifications.error("No active Harness session to rename", "ForgeHarness")
    return
  end
  state.pending_fork_rename = nil
  local request = { opening_exchange_id = opening_exchange_id }
  state.rename_request = request
  local generation, epoch = client.host_get_generation(), state.runtime_epoch
  local session_id, previous_name = active.id, active.name or ""
  local function progress(text)
    state.rename_status = text
    refresh()
  end
  local function current()
    return state.rename_request == request and client.host_get_generation() == generation
      and state.runtime_epoch == epoch and state.session ~= nil and state.session.id == session_id
  end
  local function save(value, generated)
    if not current() then return end
    rpc.active.rename(session_id, {
      session_id = session_id, name = value, expected_name = generated and previous_name or nil,
      opening_exchange_id = opening_exchange_id,
    }, function(result, failure)
      if not current() then return end
      state.rename_status = nil
      if not opening_exchange_id then state.rename_request = nil end
      if failure then
        notifications.error(failure, "Harness rename")
      elseif result and type(result.name) == "string" then
        state.session.name = result.name
      else
        notifications.error("Session rename completed without a name", "Harness rename")
      end
      refresh()
    end)
  end
  name = vim.trim(name)
  if name ~= "" then
    if state.rename_status then progress(nil) end
    save(name, false)
    return
  end
  local function receive(result, failure)
    if not current() then return end
    if (state.session.name or "") ~= previous_name then progress(nil) return end
    if failure or not result or type(result.text) ~= "string" or vim.trim(result.text) == "" then
      if not opening_exchange_id then state.rename_request = nil end
      progress(nil)
      notifications.error(failure or "Session name generation completed without text", "Harness rename")
      return
    end
    save(vim.trim(result.text), true)
  end
  if not opening_exchange_id then progress("Generating session name…") end
  M.utility_config(current, function(config, failure)
    if not current() then return end
    if not config then receive(nil, failure) return end
    rpc.active.document(session_id, {
      operation = "session_name", generation = config, opening_exchange_id = opening_exchange_id,
    }, receive)
  end, active.workspace)
end

return M
