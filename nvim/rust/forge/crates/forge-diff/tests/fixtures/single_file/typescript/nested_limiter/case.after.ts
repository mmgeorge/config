/** Get the sum and count clipped readings. */
function scan(peaks: number[]): [number, number] {
  let total = 0
  let clipped = 0
  for (const peak of peaks) {
    if (Number.isFinite(peak)) {
      if (peak >= 1) clipped++
    }
    total += peak
  }
  return [total, clipped]
}
