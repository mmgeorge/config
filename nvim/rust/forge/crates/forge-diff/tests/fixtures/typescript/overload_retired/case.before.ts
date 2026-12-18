export function formatStamp(value: Date): string
export function formatStamp(value: number): string
export function formatStamp(value: Date | number): string {
  const date = typeof value === "number" ? new Date(value) : value
  return date.toISOString()
}
