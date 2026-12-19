/** Keep the left channel below its ceiling. */
export function left(sample: number): number {
  const scaled = sample * 1.2
  return Math.min(scaled, 0.8)
}

/** Keep the right channel below its ceiling. */
export function right(sample: number): number {
  const scaled = sample * 1.2
  return Math.min(scaled, 0.7)
}

export const silence = 0
