local function sample(sensor)
  return sensor:read()
end

local function report(sensor, sink)
  sink:push(sample(sensor))
end

return {
  sample = sample,
  report = report,
}
