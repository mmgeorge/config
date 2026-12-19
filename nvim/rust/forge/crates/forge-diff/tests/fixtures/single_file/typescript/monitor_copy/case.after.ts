/** Send peaks to the main meter. */
export function primary(samples: number[]): number[] {
  return samples.filter(value => value > 0.8)
}
/** Send peaks to the preview meter. */
export function preview(samples: number[]): number[] {
  return samples.filter(value => value > 0.5)
}
export const meterWidth = 120
