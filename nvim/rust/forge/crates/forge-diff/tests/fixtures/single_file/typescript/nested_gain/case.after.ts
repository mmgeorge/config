const gain = 0.8
const peaks = [0.2, 0.3]

/** Get the playback levels for a track. */
function levels(gain: number): number[] {
  const scale = (value: number): number => value * gain
  return peaks.map(scale)
}

const preview = levels(0.4)
