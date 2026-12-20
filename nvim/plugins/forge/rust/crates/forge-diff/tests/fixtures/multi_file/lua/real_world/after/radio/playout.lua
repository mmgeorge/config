-- Emit deterministic events for an automation console or an offline cue sheet.
-- The consumer owns time. Reading the stream never sleeps or opens audio files.
local Playout = {}
Playout.__index = Playout

local function event(action, cue, offset)
  return {
    action = action,
    id = cue.id,
    at = offset,
    cue = cue,
    elapsed = offset - cue.start,
  }
end

local function channelFor(cue)
  if cue.live then
    return "studio"
  elseif cue.kind == "music" then
    return "deck"
  elseif cue.kind == "bed" then
    return "loop"
  end
  return "cart"
end

function Playout.new(schedule)
  return setmetatable({
    schedule = schedule,
    listeners = {},
    serial = 0,
  }, Playout)
end

-- Return an unsubscribe function bound to this registration only. A single
-- handler can subscribe to multiple events without losing its other routes.
function Playout:on(action, handler)
  assert(type(handler) == "function", "event handler must be callable")
  local listeners = self.listeners[action]
  if not listeners then
    listeners = {}
    self.listeners[action] = listeners
  end
  self.serial = self.serial + 1
  local key = self.serial
  listeners[#listeners + 1] = { key = key, handler = handler }
  return function()
    for index, entry in ipairs(listeners) do
      if entry.key == key then
        table.remove(listeners, index)
        return true
      end
    end
    return false
  end
end

function Playout:dispatch(message)
  local handlers = {}
  for _, action in ipairs({ message.action, "*" }) do
    for _, entry in ipairs(self.listeners[action] or {}) do
      handlers[#handlers + 1] = entry.handler
    end
  end
  for _, handler in ipairs(handlers) do
    handler(message)
  end
end

function Playout:events(start)
  start = start or 0
  local schedule = self.schedule
  assert(math.type(start) == "integer" and start >= 0 and start <= schedule.duration,
    "seek outside broadcast")

  local function emit(action, cue, at)
    local message = event(action, cue, at)
    message.time = schedule.clock:at(at)
    message.channel = channelFor(cue)
    coroutine.yield(message)
  end

  return coroutine.wrap(function()
    local _, first = schedule:locate(start)
    if not first then
      return
    end
    for index = first, #schedule do
      local cue = schedule.items[index]
      local position = math.max(cue.start, start)
      if position == cue.start then
        emit("start", cue, position)
      else
        emit("resume", cue, position)
      end
      if cue.vocal and cue.vocal >= position then
        emit("vocal", cue, cue.vocal)
      end
      if cue.fade then
        local fade = cue.finish - cue.fade
        emit("fade", cue, math.max(position, fade))
      end
      emit("stop", cue, cue.finish)
    end
  end)
end

function Playout:run(start)
  local count = 0
  for message in self:events(start) do
    self:dispatch(message)
    count = count + 1
  end
  return count
end

return Playout
