local Rotation = require("radio.rotation")

local Scheduler = {}
Scheduler.__index = Scheduler

local Schedule = {}
Schedule.__index = Schedule

function Scheduler.new(library, policy, bed)
  assert(bed.source and bed.label, "missing station bed")
  assert(math.type(bed.minimum) == "integer" and bed.minimum > 0, "invalid minimum bed")
  assert(math.type(bed.loop) == "integer" and bed.loop >= bed.minimum, "invalid loop")
  return setmetatable({
    library = library,
    policy = policy,
    bed = bed,
  }, Scheduler)
end

local function append(schedule, cue)
  local start = schedule.duration
  assert(cue.start == start, "gap or overlap at " .. schedule.clock:at(start))
  assert(cue.duration > 0, "empty item at " .. schedule.clock:at(start))
  assert(cue.finish == start + cue.duration, "inconsistent timing for " .. cue.id)
  schedule.duration = cue.finish
  schedule.items[#schedule.items + 1] = cue
end

local function music(track, start)
  return {
    id = track.id,
    kind = "music",
    label = track.label,
    artist = track.artist,
    category = track.category,
    source = track.source,
    start = start,
    finish = start + track.duration,
    duration = track.duration,
    vocal = track.intro > 0 and start + track.intro or nil,
  }
end

local function bridge(bed, start, finish)
  local duration = finish - start
  assert(duration >= bed.minimum, "fixed cues leave too little time for a bed")
  return {
    id = "bed-" .. start,
    kind = "bed",
    label = bed.label,
    source = bed.source,
    start = start,
    finish = finish,
    duration = duration,
    repeats = (duration - 1) // bed.loop,
    fade = math.min(4, duration),
  }
end

function Scheduler:build(clock)
  local rotation = Rotation.new(self.library, self.policy)
  local schedule = setmetatable({
    clock = clock,
    duration = 0,
    items = {},
    gaps = {},
  }, Schedule)

  for start, finish, fixed in clock:windows() do
    local cursor = start
    while cursor < finish do
      local track, rejected = rotation:choose(cursor, finish - cursor, self.bed.minimum)
      if track then
        append(schedule, music(track, cursor))
        rotation:record(track, cursor)
      else
        local fill = bridge(self.bed, cursor, finish)
        append(schedule, fill)
        schedule.gaps[#schedule.gaps + 1] = {
          start = cursor,
          duration = fill.duration,
          rejected = rejected,
          nextCue = fixed and fixed.label or "sign-off",
        }
      end
      cursor = schedule.duration
    end
    if fixed then
      append(schedule, fixed)
    end
  end
  assert(schedule.duration == clock.duration, "schedule ends outside the clock")
  return schedule
end

function Schedule:__len()
  return #self.items
end

-- Cue intervals are half-open. A seek to a boundary selects the incoming item.
function Schedule:locate(offset)
  local lo, hi = 1, #self.items
  while lo <= hi do
    local mid = (lo + hi) // 2
    local cue = self.items[mid]
    if offset < cue.start then
      hi = mid - 1
    elseif offset >= cue.finish then
      lo = mid + 1
    else
      return cue, mid
    end
  end
end

function Schedule:visit(callback)
  for index, cue in ipairs(self.items) do
    if callback(cue, index, self.clock:at(cue.start)) == false then
      return index
    end
  end
end

return Scheduler
