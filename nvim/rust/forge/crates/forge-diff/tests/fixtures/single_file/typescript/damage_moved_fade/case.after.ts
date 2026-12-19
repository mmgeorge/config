const leadSeconds = 20

/** Get the total length including lead time. */
function duration(seconds: number): number {
  return seconds + leadSeconds
}

/** Get the gain at the given elapsed time. */
function fade(elapsed: number): number {
  return Math.min(1, elapsed / leadSeconds)
}
