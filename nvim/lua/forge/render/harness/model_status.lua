local M = {}
local speed_icon = { fast = "󱐌", ultrafast = "󱐋" }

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
