export function compact<T>(rows: (T | null)[]): T[] {
  return rows.filter((row): row is T => row !== null)
}

export function names(rows: { name: string }[]): string[] {
  return rows.map(row => row.name)
}
