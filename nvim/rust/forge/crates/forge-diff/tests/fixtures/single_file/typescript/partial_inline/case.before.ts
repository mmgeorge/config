/** Convert seconds to a whole number of ticks. */
function ticks(seconds: number): number {
  return Math.round(seconds * 960)
}

const preview = ticks(0.75)
const master = ticks(1.5)
