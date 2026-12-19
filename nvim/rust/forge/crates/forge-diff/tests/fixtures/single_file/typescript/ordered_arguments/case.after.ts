/** Get the playhead position. */
function cursor(rate: number, count: number, offset: number): number {
  const frame = frameAt(count, rate)
  return frame + offset
}

/** Get the whole frame within a clip. */
function frameAt(count: number, rate: number): number {
  const elapsed = count / rate
  const frame = Math.floor(elapsed * 24)
  return frame
}
