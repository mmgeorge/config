/** Get the playhead position. */
function cursor(rate: number, count: number, offset: number): number {
  const elapsed = count / rate
  const frame = Math.floor(elapsed * 24)
  return frame + offset
}
