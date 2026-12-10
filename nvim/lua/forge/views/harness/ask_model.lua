local M = {}
local client = require("forge.client")
local model_options = require("forge.views.harness.model_options")

---@class ForgeAskModelSelection
---@field model? string
---@field effort? string
---@field service_tier? string

---Resolve the current Ask selection against the source session and its catalog.
---@param state ForgeHarnessPresentationState
---@param model_list table[]?
---@return ForgeAskModelSelection
function M.selection(state, model_list)
  local ask, active = state.ask_model or {}, state.session
  if ask.model then return ask end
  local id = active.resolved_model or active.model or "default"
  local model = model_options.find(model_list, id)
  return { model = model and model.id or id, effort = active.effort, service_tier = active.service_tier }
end

---Commit Ask settings for this session's provider.
---@param state ForgeHarnessPresentationState
---@param selection ForgeAskModelSelection
---@param callback fun(failure?: string)
function M.configure(state, selection, callback)
  local id, provider = state.session.id, state.session.provider
  client.request({ session_id = id, method = "session.active.configure", params = { ask_model = selection } }, function(result, failure)
    if not state.session or state.session.id ~= id or state.session.provider ~= provider then
      callback("The source session changed while applying Ask settings")
      return
    end
    if failure or not result or type(result.ask_model) ~= "table" then
      callback(failure or (result and result.error) or "The host did not confirm the Ask settings")
      return
    end
    state.ask_model = vim.deepcopy(result.ask_model)
    callback()
  end)
end

return M
