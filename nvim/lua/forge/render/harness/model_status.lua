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

return M
