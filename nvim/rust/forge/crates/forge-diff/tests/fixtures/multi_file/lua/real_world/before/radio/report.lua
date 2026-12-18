local Report = {}

local function duration(seconds)
  return ("%02d:%02d"):format(seconds // 60, seconds % 60)
end

local function sortedKeys(values)
  local keys = {}
  for key in pairs(values) do
    keys[#keys + 1] = key
  end
  table.sort(keys)
  return keys
end

local function describe(cue, clock)
  local notes = {}
  if cue.live then
    notes[#notes + 1] = "LIVE"
  end
  if cue.vocal then
    notes[#notes + 1] = "vocal " .. clock:at(cue.vocal)
  end
  if cue.repeats and cue.repeats > 0 then
    notes[#notes + 1] = ("repeat ×%d"):format(cue.repeats)
  end
  if cue.fade then
    notes[#notes + 1] = ("fade %ds"):format(cue.fade)
  end
  if #notes == 0 then
    return cue.label
  end
  return cue.label .. "  [" .. table.concat(notes, ", ") .. "]"
end

function Report.runningOrder(schedule, write)
  write(tostring(schedule.clock))
  schedule:visit(function(cue, index, time)
    write(("%02d  %-12s  %s  %-8s  %s"):format(
      index, time, duration(cue.duration), cue.kind, describe(cue, schedule.clock)
    ))
  end)
end

function Report.balance(schedule, write)
  local totals = {}
  schedule:visit(function(cue)
    local group = cue.category or cue.kind
    local entry = totals[group] or { count = 0, seconds = 0 }
    entry.count = entry.count + 1
    entry.seconds = entry.seconds + cue.duration
    totals[group] = entry
  end)

  write("Air time by rotation and cue type")
  for _, group in ipairs(sortedKeys(totals)) do
    local entry = totals[group]
    local share = entry.seconds * 100 / schedule.duration
    write(("  %-10s  %2d  %s  %5.1f%%"):format(group, entry.count, duration(entry.seconds), share))
  end
end

function Report.fill(schedule, write)
  if #schedule.gaps == 0 then
    write("All junctions hit without fill.")
    return
  end
  write("Station beds")
  for _, gap in ipairs(schedule.gaps) do
    local reasons = {}
    for _, reason in ipairs(sortedKeys(gap.rejected)) do
      reasons[#reasons + 1] = ("%d %s"):format(gap.rejected[reason], reason)
    end
    local detail = #reasons == 0 and "empty rotation" or table.concat(reasons, ", ")
    write(("  %s  %s before %s (%s)"):format(
      schedule.clock:at(gap.start), duration(gap.duration), gap.nextCue, detail
    ))
  end
end

return Report
