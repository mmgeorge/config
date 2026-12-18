export function pageOptions(query) {
  const offset = Number(query.offset) || 0
  const limit = query.limit ?? 25
  const sort = query.sort || 'title'
  return { offset, limit, sort }
}
