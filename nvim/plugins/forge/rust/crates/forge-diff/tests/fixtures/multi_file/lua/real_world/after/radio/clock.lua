-- A broadcast clock covers one continuous block. Offsets are whole seconds
-- from the beginning of the block, even when it crosses local midnight.
local Clock = {}
Clock.__index = Clock

local day <const> = 24 * 60 * 60

local function parseTime(value)
  local hour, minute, second = value:match("^(%d%d):(%d%d):(%d%d)$")
  assert(hour, "expected HH:MM:SS")
  hour, minute, second = tonumber(hour), tonumber(minute), tonumber(second)
  assert(hour < 24 and minute < 60 and second < 60, "time outside local day")
  return (hour * 60 + minute) * 60 + second
end

local function seconds(value, field)
  assert(math.type(value) == "integer" and value >= 0, field .. " must be whole seconds")
  return value
end

function Clock.new(name, start, duration)
  assert(type(name) == "string" and name ~= "", "missing show name")
  assert(seconds(duration, "duration") > 0 and duration <= day, "invalid block length")
  return setmetatable({
    name = name,
    start = parseTime(start),
    duration = duration,
    marks = {},
    names = {},
  }, Clock)
end

function Clock:at(offset)
  local absolute = self.start + seconds(offset, "offset")
  local time = absolute % day
  local hour = time // 3600
  local minute = time // 60 % 60
  local suffix = absolute >= day and (" +%dd"):format(absolute // day) or ""
  return ("%02d:%02d:%02d%s"):format(hour, minute, time % 60, suffix)
end

function Clock:__tostring()
  return ("%s · %s – %s"):format(self.name, self:at(0), self:at(self.duration))
end

function Clock:pin(offset, item)
  seconds(offset, "cue position")
  local finish = offset + seconds(item.duration, "cue length")
  assert(item.duration > 0 and finish <= self.duration, "cue outside broadcast")
  assert(item.id and not self.names[item.id], "missing or duplicate cue ID")
  assert(item.label and item.kind, "incomplete cue")

  local index = #self.marks + 1
  for i, mark in ipairs(self.marks) do
    if finish <= mark.start then
      index = i
      break
    end
    assert(offset >= mark.finish, "cue overlaps " .. mark.label)
  end

  local cue = {
    id = item.id,
    kind = item.kind,
    label = item.label,
    source = item.source,
    start = offset,
    finish = finish,
    duration = item.duration,
    live = item.live == true,
  }
  self.names[cue.id] = cue
  table.insert(self.marks, index, cue)
  return self
end

-- Each fixed cue owns the open interval immediately before it. The final
-- interval has no cue, so a show can also run straight into the next show.
function Clock:windows()
  local index, position = 0, 0
  return function()
    index = index + 1
    local mark = self.marks[index]
    if mark then
      local start = position
      position = mark.finish
      return start, mark.start, mark
    end
    if position < self.duration then
      local start = position
      position = self.duration
      return start, position
    end
  end
end

return Clock
