/** Skip silent clips. */
export function playing(db: number): boolean {
  return Number.isFinite(db) && db > -60
}

/** Get the range of supported decibel values. */
export function range(values: number[]): [number, number] {
  const levels = values.filter(Number.isFinite)
  return [Math.min(...levels), Math.max(...levels)]
}

/** Get the output level in decibels. */
export function level(amplitude: number): number {
  return 20 * Math.log10(Math.abs(amplitude))
}

/** Skip silent clips. */
export function recording(db: number): boolean {
  return Number.isFinite(db) && db > -60
}
