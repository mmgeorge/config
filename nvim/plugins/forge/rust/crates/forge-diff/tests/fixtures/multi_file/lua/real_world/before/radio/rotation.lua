-- A rotation belongs to one running order. History is measured in seconds
-- since sign-on. A negative timestamp describes a play on the preceding show.
local Rotation = {}
Rotation.__index = Rotation

local function interval(value)
  assert(math.type(value) == "integer" and value >= 0, "invalid repeat interval")
  return value
end

local function remember(history, key, at)
  local play = history[key]
  if play then
    play.count = play.count + 1
    play.last = math.max(at, play.last)
  else
    history[key] = { count = 1, last = at }
  end
end

function Rotation.new(library, policy)
  local pattern = policy.pattern
  assert(#pattern > 0, "a rotation needs at least one category")
  local self = setmetatable({
    library = library,
    pattern = pattern,
    trackGap = interval(policy.trackGap),
    artistGap = interval(policy.artistGap),
    cleanOnly = policy.cleanOnly == true,
    accept = policy.accept,
    position = 1,
    tracks = {},
    artists = {},
  }, Rotation)

  for _, play in ipairs(policy.previous or {}) do
    local track = assert(library:find(play.id), "unknown previous track " .. play.id)
    assert(play.at < 0, "history must precede the show")
    remember(self.tracks, track.id, play.at)
    remember(self.artists, track.artistId, play.at)
  end
  return self
end

function Rotation:record(track, at)
  remember(self.tracks, track.id, at)
  remember(self.artists, track.artistId, at)
  self.position = self.position % #self.pattern + 1
end

function Rotation:available(track, at)
  if self.cleanOnly and track.explicit then
    return false, "explicit"
  end
  local song = self.tracks[track.id]
  if song and at - song.last < self.trackGap then
    return false, "track gap"
  end
  local artist = self.artists[track.artistId]
  if artist and at - artist.last < self.artistGap then
    return false, "artist gap"
  end
  if self.accept and not self.accept(track, at) then
    return false, "show policy"
  end
  return true
end

local function preferred(left, right)
  if left.exact ~= right.exact then
    return left.exact
  end
  if left.distance ~= right.distance then
    return left.distance < right.distance
  end
  if left.count ~= right.count then
    return left.count < right.count
  end
  if left.last ~= right.last then
    return left.last < right.last
  end
  if left.remainder ~= right.remainder then
    return left.remainder < right.remainder
  end
  return left.track.id < right.track.id
end

-- A song can hit a junction exactly. Otherwise leave enough room for the
-- shortest playable cut of the station bed, even if the next song is rejected.
function Rotation:choose(at, budget, minimumBed)
  local seen, rejected = {}, {}
  local best
  for distance = 0, #self.pattern - 1 do
    local index = (self.position - 1 + distance) % #self.pattern + 1
    local category = self.pattern[index]
    if not seen[category] then
      seen[category] = true
      for track in self.library:select(category) do
        local remainder = budget - track.duration
        local ok, reason = self:available(track, at)
        if remainder ~= 0 and remainder < minimumBed then
          ok, reason = false, "junction"
        end
        if ok then
          local play = self.tracks[track.id]
          local candidate = {
            track = track,
            distance = distance,
            exact = remainder == 0,
            remainder = remainder,
            count = play and play.count or 0,
            last = play and play.last or -math.huge,
          }
          if not best or preferred(candidate, best) then
            best = candidate
          end
        else
          rejected[reason] = (rejected[reason] or 0) + 1
        end
      end
    end
  end
  return best and best.track, rejected
end

return Rotation
