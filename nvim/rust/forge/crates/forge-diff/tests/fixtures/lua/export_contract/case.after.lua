local function measure(sensor)
  return sensor:read()
end

local function report(sensor, sink)
  sink:push(measure(sensor))
end

return {
  sample = measure,
  report = report,
}
