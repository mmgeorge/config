export const decimalPlaces = 2

export function formatLap(milliseconds: number) {
  return (milliseconds / 1000).toFixed(2)
}
