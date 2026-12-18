local Airtime = require("radio.airtime")

---@alias CueKind "music" | "bed" | "ident" | "news" | "promo" | "weather"
---@class AirRecord
---@field id string
---@field kind CueKind
---@field label string
---@field start integer
---@field finish integer
---@field elapsed Airtime
---@field channel string

---@class AirLedger
---@field private rows AirRecord[]
---@field private open table<string, table>
---@field private listeners function[]
---@field private onRecord fun(record: AirRecord)
local Ledger = { __name = "radio.ledger" }
Ledger.__index = Ledger

---@param onRecord fun(record: AirRecord)
---@return AirLedger
function Ledger.new(onRecord)
  return setmetatable({
    rows = {},
    open = {},
    listeners = {},
    onRecord = onRecord,
  }, Ledger)
end

function Ledger:__len()
  return #self.rows
end

function Ledger:__pairs()
  return ipairs(self.rows)
end

---Public queries expose totals by editorial category or physical console.
---@param field "kind" | "channel"
---@return table<string, Airtime>
function Ledger:totals(field)
  assert(field == "kind" or field == "channel", "unknown grouping")
  local result = {}
  for _, row in pairs(self) do
    local key = row[field]
    result[key] = (result[key] or Airtime(0)) + row.elapsed
  end
  return result
end

---@private
function Ledger:begin(message)
  local channel = message.channel
  if self.open[channel] then
    error("channel already occupied: " .. channel)
  end
  self.open[channel] = {
    start = message.at,
    id = message.id,
    cue = message.cue,
  }
end

---@private
function Ledger:completeCue(message)
  local channel = message.channel
  local current = assert(self.open[channel], "stop without start")
  assert(current.id == message.id, "different cue stopped on " .. channel)
  assert(current.start < message.at, "empty or reversed transmission")

  local row = {
    id = current.id,
    kind = current.cue.kind,
    label = current.cue.label,
    channel = channel,
    start = current.start,
    finish = message.at,
    elapsed = Airtime(message.at - current.start),
  }
  self.open[channel] = nil
  self.rows[#self.rows + 1] = row
  self.onRecord(row)
end

---Opening a log partway through a show records only the monitored segment.
---@return AirLedger
function Ledger:attach(console)
  assert(#self.listeners == 0, "ledger already attached")
  local function begin(message)
    self:begin(message)
  end
  local function finish(message)
    self:completeCue(message)
  end
  self.listeners = {
    console:on("start", begin),
    console:on("resume", begin),
    console:on("stop", finish),
  }
  return self
end

function Ledger:close()
  for index = #self.listeners, 1, -1 do
    self.listeners[index]()
    self.listeners[index] = nil
  end
  self.open = {}
end

---Detach listeners even when a downstream writer raises an error.
function Ledger:__close()
  self:close()
end

return Ledger
