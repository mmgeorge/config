export type Page<Entry> = {
  items: readonly Entry[]
  total: number
  cursor?: string
  first?: Entry
}

export function head<T>(page: Page<T>) {
  return page.first ?? page.items[0]
}
