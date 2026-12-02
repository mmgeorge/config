local M = {}

---@param token_count number
---@return string
local function format_token_count(token_count)
  if token_count >= 1000000 then
    return (("%.1fM"):format(token_count / 1000000):gsub("%.0M$", "M"))
  end
  if token_count >= 1000 then
    return ("%.0fK"):format(token_count / 1000)
  end
  return tostring(token_count)
end

---@param context_usage? table
---@param policy? {enabled: boolean, threshold_tokens: number}
---@return { text: string, group: string }[]?
function M.segment(context_usage, policy)
  if type(context_usage) ~= "table" then return nil end
  local remaining_percent = tonumber(context_usage.remaining_percent)
  local size = tonumber(context_usage.size)
  if not remaining_percent or not size or size <= 0 then return nil end
  local threshold = policy and policy.enabled and policy.threshold_tokens or nil
  local compact = false
  if type(threshold) == "number" and threshold > 0 and threshold < size then
    size = threshold
    remaining_percent = math.floor(100 * math.max(0, size - context_usage.used) / size + 0.5)
    compact = true
  end
  return {
    {
      text = ("%d%% free · %s%s"):format(remaining_percent, format_token_count(size), compact and " (A)" or ""),
      group = "ForgeStatusHint",
    },
  }
end

return M
