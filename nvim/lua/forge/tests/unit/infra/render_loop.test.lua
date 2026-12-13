local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })

-- Keep timer expiry separate from delivery on the main loop.
local function clock()
  local state = { now = 0, handles = 0, queued = {} }
  stub(vim.uv, "now", function() return state.now end)
  stub(vim, "schedule_wrap", function(callback)
    return function() table.insert(state.queued, callback) end
  end)
  stub(vim.uv, "new_timer", function()
    state.handles = state.handles + 1
    local timer = {}
    function timer:start(delay, interval, callback)
      eq(interval, 0)
      state.deadline, state.wake = state.now + delay, callback
    end
    function timer:stop() state.deadline, state.wake = nil, nil end
    function timer:close() state.handles = state.handles - 1 end
    return timer
  end)
  function state.advance(now)
    state.now = now
    state.wake()
    table.remove(state.queued, 1)()
  end
  return state
end

T["one wake serves coincident deadlines and skips missed frames"] = function()
  local loop = require("forge.infra.render_loop")
  local time = clock()
  local phase, checks = {}, {}
  local stop_checks = loop.every(128, function(now) table.insert(checks, now) end)
  local stop_phase = loop.every(64, function(now) table.insert(phase, now) end)
  eq({ time.handles, time.deadline }, { 1, 64 })
  time.advance(64)
  eq(checks, {})
  eq(time.deadline, 128)
  time.advance(128)
  time.advance(403)
  eq(phase, { 64, 128, 403 })
  eq(checks, { 128, 403 })
  eq(time.deadline, 448)
  stop_phase()
  eq(time.deadline, 512)
  stop_checks()
  eq(time.handles, 0)
end

T["retirement invalidates queued wakes and a callback can replace itself"] = function()
  local loop = require("forge.infra.render_loop")
  local time = clock()
  local calls = 0
  local stop = loop.every(64, function() calls = calls + 1 end)
  time.now = 64
  time.wake()
  stop()
  stop()
  stop = loop.every(64, function(now)
    calls = calls + 1
    stop()
    stop = loop.every(120, function()
      calls = calls + 1
      stop()
    end, now)
  end)
  table.remove(time.queued, 1)()
  eq(calls, 0)
  time.advance(132)
  eq({ calls, time.deadline }, { 1, 252 })
  time.advance(252)
  eq({ calls, time.handles }, { 2, 0 })
end

return T
