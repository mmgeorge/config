/** Get the highest sample magnitude. */
function measure(samples: number[]): number {
  return samples.reduce((peak, sample) => Math.max(peak, Math.abs(sample)), 0)
}

/** Get a clipping warning for the track. */
function clipped(samples: number[]): boolean {
  return measure(samples) >= 1
}
