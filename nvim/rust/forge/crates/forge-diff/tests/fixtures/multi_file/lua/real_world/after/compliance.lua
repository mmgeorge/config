-- Run from lua/integration/ with Lua 5.4. An optional argument selects traffic or music.
local Clock = require("radio.clock")
local Library = require("radio.library")
local Playout = require("radio.playout")
local Scheduler = require("radio.scheduler")
local Airtime = require("radio.airtime")
local Ledger = require("radio.ledger")
local Format = require("radio.log_format")

local stations <const> = {
  ["BR-09"] = { city = "Niterói", show = "Amanhecer", minimum = Airtime.minutes(2) },
  ["BR-12"] = { city = "Paraty", show = "Costa Verde", minimum = Airtime.minutes(4) },
}

local function bulletin(station)
  local clock = Clock.new(station.show, "06:55:00", 300)
  clock:pin(0, {
    id = "opening", kind = "ident", label = "Bom dia, " .. station.city,
    duration = 10, source = "carts/opening.wav",
  })
  clock:pin(230, {
    id = "traffic", kind = "news", live = true,
    label = "Trânsito · marés 🌊", duration = 70,
  })
  local library = Library.new({
    {
      id = "sol", title = 'Luz do "Sol"', artist = "Vento Sul",
      duration = 185, intro = 8, category = "local", source = "music/sol.flac",
    },
  })
  local scheduler = Scheduler.new(library, {
    pattern = { "local" }, trackGap = 900, artistGap = 600,
  }, {
    label = "Ponte", source = "carts/ponte.wav", minimum = 5, loop = 30,
  })
  return scheduler:build(clock)
end

---@param ledger AirLedger
---@return Airtime
local function monitoredTime(ledger)
  local total = Airtime(0)
  for _, row in pairs(ledger) do
    total = total + row.elapsed
  end
  return total
end

local function report(station, schedule, format)
  local console = Playout.new(schedule)
  local capture = Format.bind(format, schedule.clock, print)
  local ledger <close> = Ledger.new(capture):attach(console)
  console:run()

  local total = monitoredTime(ledger)
  local music = ledger:totals("kind").music or Airtime(0)
  local missing = station.minimum - music
  io.stderr:write(("%s · %s music · %.1f%% of %s\n"):format(
    station.city, tostring(music), music:share(total) or 0, tostring(total)
  ))
  if Airtime(0) < missing then
    io.stderr:write("Local music shortfall: ", tostring(missing), "\n")
  end
end

local function main(preset, code)
  local station = assert(stations[code or "BR-09"], "unknown station")
  local format
  if preset then
    local create = assert(Format.presets[preset], "expected traffic or music")
    format = create()
  else
    format = Format.new("station", "on-air", "title", "elapsed", "channel")
      :column("station", function() return station.city end)
  end
  report(station, bulletin(station), format)
end

main(...)
