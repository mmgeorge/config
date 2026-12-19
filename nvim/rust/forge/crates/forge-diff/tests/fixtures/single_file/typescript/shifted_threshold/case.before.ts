/** Check the peak against the hardware limit. */
function exceeds(peak: number): boolean {
  const magnitude = Math.abs(peak)
  return magnitude > 1
}

/** Get the total power of all channels. */
function power(peaks: number[]): number {
  return peaks.reduce((sum, peak) => sum + peak * peak, 0)
}

const warning = exceeds(1)
