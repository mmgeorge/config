local M = {}

M.frame_list = { "⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏" }
--- Target duration of one animation frame in milliseconds.
M.frame_interval_ms = 64
--- Clockwise circle frames shared by loading lists and check trees.
M.circle_frame_list = { "◐", "◓", "◑", "◒" }
M.circle_frame_interval_ms = 128

---@param now_ms integer
---@return string
function M.frame_at(now_ms)
  return M.frame_list[math.floor(now_ms / M.frame_interval_ms) % #M.frame_list + 1]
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
  local timer = assert(vim.uv.new_timer())
  local stopped = false
  local function stop()
    if stopped then return end
    stopped = true
    timer:stop()
    timer:close()
  end
  local function tick()
    if stopped then return end
    if not current() then stop() return end
    update(M.frame_at(vim.uv.now()))
  end
  timer:start(M.frame_interval_ms, M.frame_interval_ms, vim.schedule_wrap(tick))
  tick()
  return stop
end

return M
