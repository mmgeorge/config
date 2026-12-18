type Scalar = string | number | null

export function usable(value: Scalar): boolean {
  if (typeof value === "number") return Number.isFinite(value)
  return typeof value === "string" && value.trim().length > 0
}
