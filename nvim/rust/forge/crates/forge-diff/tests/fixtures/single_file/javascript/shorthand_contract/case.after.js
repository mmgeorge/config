export function catalog(shelves) {
  const total = shelves.length
  return {
    count: total,
    labels: shelves.map(shelf => shelf.count),
  }
}
