local M = {}
local model_options = require("forge.views.harness.model_options")
local speed_icon = { fast = "󱐌", ultrafast = "󱐋" }

---Use the same provider labels and thinking defaults in the timeline and prompt borders.
---@param catalog table[]?
---@param id string
---@param effort? string
---@param saved_label? string
---@param thinking_model? string
---@return string
function M.describe(catalog, id, effort, saved_label, thinking_model)
  local label = model_options.label(catalog, id, saved_label)
  local model = model_options.find(catalog, thinking_model or id)
  return label .. " " .. model_options.thinking(model, effort)
end

---@param text string Model label and thinking text.
---@param tier? string
---@return { text: string, group: string }[]
function M.segments(text, tier)
  local status = {}
  if speed_icon[tier] then
    status[1] = { text = speed_icon[tier], group = tier == "ultrafast" and "ForgeHarnessUltrafast" or "ForgeStatusLabel" }
    text = " " .. text
  end
  status[#status + 1] = { text = text, group = "ForgeStatusLabel" }
  return status
end

---Resolve the applied model, selected changes, thinking level and speed for a prompt.
---@param active table
---@param selected table
---@param catalog? table[]
---@return string text
---@return string tier
function M.selection(active, selected, catalog)
  local defaults = require("forge.infra.config").options.harness
  local configured = active.model or defaults.model
  local resolved = type(active.resolved_model) == "string" and active.resolved_model or nil
  local displayed = resolved or configured
  if selected.model ~= configured then displayed = selected.model end
  if displayed == "default" then
    local model = model_options.find(catalog, displayed)
    if model then displayed = model.id end
  end
  local label = displayed == active.model and type(active.model_label) == "string" and active.model_label or nil
  local thinking = selected.model == "default" and configured == "default" and resolved or selected.model
  local description = M.describe(catalog, displayed, selected.effort, label, thinking)
  local waiting = selected.waiting and (selected.model ~= configured
    or selected.effort ~= (active.effort or defaults.effort)
    or selected.service_tier ~= (active.service_tier or "default"))
  return description .. (waiting and "*" or ""), selected.service_tier
end

return M
