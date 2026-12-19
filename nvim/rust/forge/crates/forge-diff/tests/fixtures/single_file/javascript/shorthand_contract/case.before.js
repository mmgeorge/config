export function catalog(shelves) {
  const count = shelves.length
  return {
    count,
    labels: shelves.map(shelf => shelf.count),
  }
}
