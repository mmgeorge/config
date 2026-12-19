/** Get the sum and count clipped readings. */
function scan(peaks: number[]): [number, number] {
  let total = 0
  let clipped = 0
  for (const peak of peaks) {
    total += peak
  }
  for (const peak of peaks) {
    if (peak > 1) clipped++
  }
  return [total, clipped]
}
