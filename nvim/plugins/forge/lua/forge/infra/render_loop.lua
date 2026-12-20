---Share one wake between active visual updates. A subscriber owns its drawing and
---lifetime. Ordinary editor events and host requests never wait on this timer.
local M = {}

---@class ForgeAnimation
---@field interval integer
---@field due integer
---@field draw fun(now: integer)

---@type table<ForgeAnimation, boolean>
local active = {}
---@type uv.uv_timer_t?
local timer
---@type integer?
local armed
local dispatching = false
local arm

local function draw_due()
  local now = vim.uv.now()
  local due = {}
  for animation in pairs(active) do
    if now >= animation.due then due[#due + 1] = animation end
  end
  -- Drawing can subscribe, unsubscribe or replace other views. Recheck membership
  -- and skip missed frames without shifting the next deadline.
  dispatching = true
  for _, animation in ipairs(due) do
    if active[animation] then
      animation.due = now + animation.interval - (now - animation.due) % animation.interval
      local ok, failure = xpcall(animation.draw, debug.traceback, now)
      if not ok then
        active[animation] = nil
        vim.notify("Forge animation failed: " .. tostring(failure), vim.log.levels.ERROR)
      end
    end
  end
  dispatching = false
  arm()
end

arm = function()
  if dispatching then return end
  local earliest
  for animation in pairs(active) do
    if not earliest or animation.due < earliest then earliest = animation.due end
  end
  if earliest and earliest == armed then return end
  if not earliest then
    armed = nil
    if timer then timer:stop() timer:close() timer = nil end
    return
  end
  local handle = assert(timer)
  armed = earliest
  handle:start(math.max(0, earliest - vim.uv.now()), 0, vim.schedule_wrap(function()
    if handle ~= timer or armed ~= earliest then return end
    armed = nil
    draw_due()
  end))
end

---Align visual updates to the monotonic clock or a local animation start.
---@param interval integer Milliseconds per frame.
---@param draw fun(now: integer)
---@param origin? integer
---@return fun() stop
function M.every(interval, draw, origin)
  assert(interval > 0, "Animation intervals must be positive")
  timer = timer or assert(vim.uv.new_timer(), "Cannot create Forge animation timer")
  local now = vim.uv.now()
  local animation = {
    interval = interval, draw = draw,
    due = now + interval - (now - (origin or 0)) % interval,
  }
  active[animation] = true
  arm()
  return function()
    active[animation] = nil
    arm()
  end
end

return M
