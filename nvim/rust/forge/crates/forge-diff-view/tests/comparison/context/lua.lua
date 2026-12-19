local function offline() return 0 end
local function score(hits, misses)
    local total = hits + misses
    if total == 0 then return offline() end
    local correct = hits * 100
    local points = correct / total
    return math.min(75, points)
end
