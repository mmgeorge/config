const bars = 8

/** Get the beat count for a custom track. */
function beats(lengthInBars: number): number {
  return lengthInBars * 4
}

const standard = beats(bars)
