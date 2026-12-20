-- Run from lua/integration/ with Lua 5.4: lua demo.lua
-- The paths are cart identifiers for a simulated studio. No audio files are required.
local Clock = require("radio.clock")
local Library = require("radio.library")
local Playout = require("radio.playout")
local Report = require("radio.report")
local Scheduler = require("radio.scheduler")

local function record(id, artist, title, category, duration, intro, options)
  options = options or {}
  return {
    id = id,
    source = "music/" .. id .. ".flac",
    artist = artist,
    artistId = options.artistId,
    title = title,
    category = category,
    duration = duration,
    intro = intro,
    tags = options.tags,
    explicit = options.explicit,
  }
end

local catalog = Library.new({
  record("a01", "Inès Delmar", "Les fenêtres", "current", 199, 12, { artistId = "delmar" }),
  record("a02", "Buoy 7", "Night Signal", "current", 204, 0),
  record("a03", "Sora 花", "午後の雨", "current", 180, 8),
  record("a04", "Mica South", "Every Last Train", "current", 231, 11, { explicit = true }),
  record("a05", "Edda & Jón", "Tími", "current", 191, 17),
  record("g01", "Tide Pool", "Sea Glass", "gold", 215, 14),
  record("g02", "Sora 花", "Copper Dawn", "gold", 173, 5),
  record("g03", "Spare Key", "Northbound", "gold", 226, 9, { tags = { "loud" } }),
  record("g04", "Ocean Drive", "Quiet Streets", "gold", 186, 0),
  record("g05", "Inès Delmar Trio", "Au large", "gold", 247, 21, { artistId = "delmar" }),
  record("l01", "Glass Lift", "Pine Needle", "local", 155, 4, { tags = { "debut" } }),
  record("l02", "Buoy 7", "Harbour Lights", "local", 174, 12),
  record("l03", "Onda Azul", "Maré baixa", "local", 201, 7),
  record("l04", "Faro", "Orilla", "local", 142, 9, { tags = { "debut" } }),
})

local function midnightClock()
  local clock = Clock.new("Radio Brisa · Night Watch", "23:45:00", 1800)
  clock:pin(0, {
    id = "open", label = "Night Watch theme", kind = "ident",
    source = "carts/night-watch.wav", duration = 15,
  })
  clock:pin(900, {
    id = "hour", label = "午夜 · Midnight bulletin", kind = "news",
    live = true, duration = 120,
  })
  clock:pin(460, {
    id = "harbour", label = "Harbour forecast", kind = "weather",
    live = true, duration = 40,
  })
  clock:pin(1020, {
    id = "return", label = "Radio Brisa 94.7", kind = "ident",
    source = "carts/station.wav", duration = 10,
  })
  clock:pin(1440, {
    id = "arts", label = "Community arts calendar", kind = "promo",
    source = "carts/arts.wav", duration = 30,
  })
  return clock
end

local policy = {
  pattern = { "current", "gold", "local", "gold" },
  trackGap = 1500,
  artistGap = 600,
  previous = {
    { id = "g01", at = -360 },
    { id = "a02", at = -110 },
  },
  cleanOnly = true,
  accept = function(track, at)
    if at >= 900 and track.tags.loud then
      return false
    end
    return true
  end,
}

local bed = {
  label = "🌊 Breakwater instrumental",
  source = "carts/breakwater.wav",
  minimum = 6,
  loop = 30,
}

local function catalogNotes(library)
  print(("Library · %d recordings"):format(#library))
  for _, group in ipairs(library:summary()) do
    print(("  %s · %d of %d clean"):format(group.name, group.clean, group.total))
  end
  local function debut(track)
    return track.tags.debut and not track.explicit
  end
  for track in library:select("local", debut) do
    print("  First play candidate · " .. track.label)
  end
end

local function monitor(schedule)
  local console = Playout.new(schedule)
  local function announce(message)
    if message.channel == "studio" then
      print(message.time, "Open studio mic", message.cue.label)
    end
  end
  console:on("start", announce)
  console:on("resume", function(message)
    print(message.time, "Already on air", message.cue.label, message.elapsed .. "s elapsed")
  end)
  console:on("stop", function(message)
    if message.channel == "studio" then
      print(message.time, "Close studio mic")
    end
  end)
  local disconnect
  disconnect = console:on("vocal", function(message)
    print(message.time, "First vocal after join", message.cue.artist)
    disconnect()
  end)

  print("Console · join ten seconds before midnight")
  local count = console:run(890)
  print(("%d automation events processed"):format(count))
end

local scheduler = Scheduler.new(catalog, policy, bed)
local schedule = scheduler:build(midnightClock())
catalogNotes(catalog)
Report.runningOrder(schedule, print)
Report.balance(schedule, print)
Report.fill(schedule, print)
monitor(schedule)
