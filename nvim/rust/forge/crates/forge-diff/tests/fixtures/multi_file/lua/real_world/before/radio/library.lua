local Library = {}
Library.__index = Library

local function nonempty(value, field)
  assert(type(value) == "string" and value:find("%S"), "invalid " .. field)
  return value
end

local function normalizeTags(tags)
  local result = {}
  for _, tag in ipairs(tags or {}) do
    result[nonempty(tag, "tag")] = true
  end
  return result
end

local function trackRecord(item)
  local duration = item.duration
  assert(math.type(duration) == "integer" and duration > 0, "invalid track length")
  local intro = item.intro or 0
  assert(math.type(intro) == "integer" and intro >= 0 and intro < duration, "invalid intro")

  local artist = nonempty(item.artist, "artist")
  local title = nonempty(item.title, "title")
  return {
    id = nonempty(item.id, "track ID"),
    label = artist .. " — " .. title,
    artist = artist,
    artistId = item.artistId or artist,
    title = title,
    duration = duration,
    intro = intro,
    category = nonempty(item.category, "rotation category"),
    source = nonempty(item.source, "asset location"),
    tags = normalizeTags(item.tags),
    explicit = item.explicit == true,
  }
end

function Library.new(records)
  local self = setmetatable({
    tracks = {},
    byId = {},
    byCategory = {},
  }, Library)
  for _, record in ipairs(records) do
    self:add(record)
  end
  return self
end

function Library:add(item)
  local track = trackRecord(item)
  assert(not self.byId[track.id], "duplicate asset " .. track.id)
  local category = self.byCategory[track.category]
  if not category then
    category = {}
    self.byCategory[track.category] = category
  end
  self.tracks[#self.tracks + 1] = track
  category[#category + 1] = track
  self.byId[track.id] = track
  return track
end

function Library:__len()
  return #self.tracks
end

function Library:__pairs()
  local index = 0
  return function()
    index = index + 1
    local track = self.tracks[index]
    if track then
      return track.id, track
    end
  end
end

function Library:find(id)
  return self.byId[id]
end

-- Each producer can hold an independent iterator while preparing a show.
function Library:select(category, accept)
  local tracks = category and self.byCategory[category] or self.tracks
  if category and not self.byCategory[category] then
    tracks = {}
  end
  local index = 0
  return function()
    while index < #tracks do
      index = index + 1
      local track = tracks[index]
      if not accept or accept(track) then
        return track
      end
    end
  end
end

function Library:summary()
  local result = {}
  for name, tracks in pairs(self.byCategory) do
    local count, seconds = 0, 0
    for _, track in ipairs(tracks) do
      if not track.explicit then
        count = count + 1
        seconds = seconds + track.duration
      end
    end
    result[#result + 1] = {
      name = name,
      total = #tracks,
      clean = count,
      seconds = seconds,
    }
  end
  table.sort(result, function(a, b)
    return a.name < b.name
  end)
  return result
end

return Library
