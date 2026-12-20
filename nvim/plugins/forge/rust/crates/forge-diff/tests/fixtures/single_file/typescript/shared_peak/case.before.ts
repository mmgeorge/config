/** Measure the clipped and unclipped peak. */
function report(samples: number[]): number[] {
  const peak = Math.max(...samples)
  const clipped = Math.min(peak, 1)
  const lost = Math.max(0, peak - 1)
  return [clipped, lost]
}
