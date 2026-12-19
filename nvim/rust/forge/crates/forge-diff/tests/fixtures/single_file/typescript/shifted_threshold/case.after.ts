/** Get the total power of all channels. */
function power(peaks: number[]): number {
  return peaks.reduce((sum, peak) => sum + peak * peak, 0)
}

/** Check the peak against the hardware limit. */
function clips(peak: number): boolean {
  const magnitude = Math.abs(peak)
  return magnitude >= 1
}

const warning = clips(1)
