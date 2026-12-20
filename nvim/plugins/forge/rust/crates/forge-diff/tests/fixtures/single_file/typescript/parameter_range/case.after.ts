type Bounds = { start: number, end: number }

/** Get the playable part of a clip. */
function excerpt(samples: number[], bounds: Bounds): number[] {
  return samples.slice(bounds.start, bounds.end)
}

const take = [1, 2, 3, 4]
const verse = excerpt(take, { start: 1, end: 3 })
