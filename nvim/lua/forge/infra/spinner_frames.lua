---Braille frames shared by progress notifications and buffer animations.
local M = { frames = { "⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏" } }

---@param elapsed_ms integer
---@param interval_ms integer
---@return string
function M.at(elapsed_ms, interval_ms)
  return M.frames[math.floor(elapsed_ms / interval_ms) % #M.frames + 1]
end

return M
