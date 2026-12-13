local frames = require("forge.infra.spinner_frames")
local render_loop = require("forge.infra.render_loop")
local M = {}

M.frame_list = frames.frames
--- Target duration of one animation frame in milliseconds.
M.frame_interval_ms = 64
--- Clockwise circle frames shared by loading lists and check trees.
M.circle_frame_list = { "◐", "◓", "◑", "◒" }
M.circle_frame_interval_ms = 128

---@param now_ms integer
---@return string
function M.frame_at(now_ms)
  return frames.at(now_ms, M.frame_interval_ms)
end

---@param now_ms integer
---@return string
function M.circle_frame_at(now_ms)
  return M.circle_frame_list[math.floor(now_ms / M.circle_frame_interval_ms) % #M.circle_frame_list + 1]
end

---@param current fun(): boolean
---@param update fun(frame: string)
---@return fun()
function M.watch(current, update)
  if not current() then return function() end end
  local frame = M.frame_at(vim.uv.now())
  update(frame)
  local stop
  stop = render_loop.every(M.frame_interval_ms, function(now)
    if not current() then stop() return end
    local next_frame = M.frame_at(now)
    if next_frame == frame then return end
    frame = next_frame
    update(frame)
  end)
  return stop
end

return M
