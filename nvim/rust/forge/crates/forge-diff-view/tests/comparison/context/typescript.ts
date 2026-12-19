class Preview {
  score() { return 0 }
}
class Survey {
  score(hits: number, misses: number) {
    const total = hits + misses
    if (!total) return 0
    const ratio = hits / total
    const percent = Math.round(100 * ratio)
    return Math.min(percent, 75)
  }
}
