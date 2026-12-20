const barCount = 20

/** Get the length in beats. */
function lengthInBeats(bars: number): number {
  return bars * 4
}

/** Get the length in eighth notes. */
function eighths(bars: number): number {
  return lengthInBeats(bars) * 2
}
