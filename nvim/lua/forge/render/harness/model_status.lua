local M = {}
local model_options = require("forge.views.harness.model_options")
local speed_icon = { fast = "󱐌", ultrafast = "󱐋" }

---Use the same provider labels and thinking defaults in the timeline and prompt borders.
---@param catalog table[]?
---@param id string
---@param effort? string
---@param saved_label? string
---@return string
function M.describe(catalog, id, effort, saved_label)
  local label = model_options.label(catalog, id, saved_label)
  local model = model_options.find(catalog, id)
  local thinking = model_options.thinking(model, effort)
  return thinking and (model or model_options.concrete(id)) and (label .. " " .. thinking) or label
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
  local displayed = selected.model or configured
  if not model_options.concrete(displayed) then
    displayed = "default"
  end
  local label = displayed == active.model and type(active.model_label) == "string" and active.model_label or nil
  local description = M.describe(catalog, displayed, selected.effort, label)
  local waiting = selected.waiting and (selected.model ~= configured
    or selected.effort ~= (active.effort or defaults.effort)
    or selected.service_tier ~= (active.service_tier or "default"))
  return description .. (waiting and "*" or ""), selected.service_tier
end

return M
