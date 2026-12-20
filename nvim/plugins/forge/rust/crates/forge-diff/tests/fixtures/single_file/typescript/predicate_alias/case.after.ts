export function compact<T>(rows: (T | null)[]): T[] {
  return rows.filter((item): item is T => item !== null)
}

export function names(rows: { name: string }[]): string[] {
  return rows.map(row => row.name)
}
