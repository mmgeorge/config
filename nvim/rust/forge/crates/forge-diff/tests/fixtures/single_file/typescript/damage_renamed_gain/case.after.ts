const limit = 20

/** Get gain after trimming a peak. */
function attenuate(peak: number): number {
  return Math.max(0, peak - limit)
}

const reference = attenuate(84)
