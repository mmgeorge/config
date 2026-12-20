/** Check whether a track has room for another layer. */
function room(levels: number[]): boolean {
  return levels.every(level => Math.abs(level) < 0.6)
}

const warning = [0.9].some(level => level > 0.8)
