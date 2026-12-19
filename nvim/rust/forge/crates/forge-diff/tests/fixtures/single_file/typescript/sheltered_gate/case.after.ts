/** Get an unmodified signal level. */
function read(raw: number): number {
  return Math.abs(raw)
}

class Monitor {
  /** Check the meter alarm. */
  static overload(peak: number): boolean {
    return peak >= 0.99
  }
}

const warning = Monitor.overload(read(-1))
