/** Measure the clipped and unclipped peak. */
function report(samples: number[]): number[] {
  return [ceiling(samples), overflow(samples)]
}

/** Get the highest representable sample. */
function ceiling(samples: number[]): number {
  const peak = Math.max(...samples)
  const clipped = Math.min(peak, 1)
  return clipped
}

/** Get the excess above the ceiling. */
function overflow(samples: number[]): number {
  const peak = Math.max(...samples)
  const lost = Math.max(0, peak - 1)
  return lost
}
