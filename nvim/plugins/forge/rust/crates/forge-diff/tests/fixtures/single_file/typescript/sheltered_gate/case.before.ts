/** Check the meter alarm. */
function overload(peak: number): boolean {
  return peak > 0.99
}

/** Get an unmodified signal level. */
function read(raw: number): number {
  return Math.abs(raw)
}

const warning = overload(read(-1))
