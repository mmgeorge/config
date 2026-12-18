---Whole-second durations used by the compliance log.
---@class Airtime
---@field seconds integer
---@operator add(Airtime): Airtime
---@operator sub(Airtime): Airtime
---@operator lt(Airtime): boolean
---@operator le(Airtime): boolean
local Airtime = { __name = "radio.airtime" }
Airtime.__index = Airtime

local minute <const>, hour <const> = 60, 3600

---@param value integer
---@return Airtime
local function new(value)
  assert(math.type(value) == "integer", "airtime must be whole seconds")
  return setmetatable({
    seconds = value,
  }, Airtime)
end

function Airtime:__add(other)
  return new(self.seconds + other.seconds)
end

function Airtime:__sub(other)
  return new(self.seconds - other.seconds)
end

function Airtime:__eq(other)
  return self.seconds == other.seconds
end

function Airtime:__lt(other)
  return self.seconds < other.seconds
end

function Airtime:__le(other)
  return self.seconds <= other.seconds
end

function Airtime:__tostring()
  local value = math.abs(self.seconds)
  local sign = self.seconds < 0 and "−" or ""
  return ("%s%02d:%02d:%02d"):format(
    sign,
    value // hour,
    value // minute % 60,
    value % 60
  )
end

---Report the percentage of a completed block occupied by this duration.
---@param block Airtime
---@return number?
function Airtime:share(block)
  if block.seconds > 0 then
    return 100 * self.seconds / block.seconds
  end
end

---@param minutes integer
---@return Airtime
function Airtime.minutes(minutes)
  return new(minutes * minute)
end

return setmetatable(Airtime, {
  __call = function(_, seconds)
    return new(seconds)
  end,
})
