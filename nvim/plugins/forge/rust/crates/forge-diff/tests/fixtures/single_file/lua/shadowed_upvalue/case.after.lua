local preset = 3

local function amplifier(gain)
  return function(sample)
    return sample * gain
  end
end

return { gain = preset, apply = amplifier(preset) }
