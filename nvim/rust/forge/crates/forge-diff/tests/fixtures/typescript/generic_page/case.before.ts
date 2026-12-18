export type Page<T> = {
  items: readonly T[]
  total: number
  first?: T
}

export function head<T>(page: Page<T>) {
  return page.first ?? page.items[0]
}
