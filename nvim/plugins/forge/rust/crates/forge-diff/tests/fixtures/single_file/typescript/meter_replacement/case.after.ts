/** Get the total energy. */
function measure(samples: number[]): number {
  return samples.reduce((sum, sample) => sum + sample * sample, 0)
}

/** Get a clipping warning for the track. */
function clipped(samples: number[]): boolean {
  return peakLevel(samples) >= 1
}

/** Get the highest sample magnitude. */
function peakLevel(samples: number[]): number {
  return samples.reduce((peak, sample) => Math.max(peak, Math.abs(sample)), 0)
}
