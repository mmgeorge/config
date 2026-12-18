local gain = 3

local function amplifier(gain)
  return function(sample)
    return sample * gain
  end
end

return { gain = gain, apply = amplifier(gain) }
