local rpc = require("forge.rpc")
local M = {}
local model_options = require("forge.shared.prompt.model_options")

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
  local selected = ask.model and ask or active
  local model = model_options.find(model_list, selected.model or "default")
  return { model = model and model.id or selected.model, effort = model_options.thinking(model, selected.effort),
    service_tier = selected.service_tier }
end

---Commit Ask settings for this session's provider.
---@param state ForgeHarnessPresentationState
---@param selection ForgeAskModelSelection
---@param callback fun(failure?: string)
function M.configure(state, selection, callback)
  local id, provider = state.session.id, state.session.provider
  rpc.active.configure(id, { ask_model = selection }, function(result, failure)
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
