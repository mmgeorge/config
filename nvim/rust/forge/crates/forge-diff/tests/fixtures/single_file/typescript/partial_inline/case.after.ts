/** Convert seconds to a whole number of ticks. */
function ticks(seconds: number): number {
  return Math.round(seconds * 960)
}

const preview = Math.round(0.75 * 960)
const master = ticks(1.5)
