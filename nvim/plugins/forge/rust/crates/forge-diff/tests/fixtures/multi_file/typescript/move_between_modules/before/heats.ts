export const lapsPerHeat = 4

export function formatLap(milliseconds: number) {
  return (milliseconds / 1000).toFixed(2)
}
