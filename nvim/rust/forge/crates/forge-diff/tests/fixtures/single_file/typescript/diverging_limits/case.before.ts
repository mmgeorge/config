/** Keep samples below the ceiling. */
export function limit(sample: number): number {
  const scaled = sample * 1.2
  return Math.min(scaled, 0.9)
}

export const silence = 0
