/** Get the playable part of a clip. */
function excerpt(samples: number[], start: number, end: number): number[] {
  return samples.slice(start, end)
}

const take = [1, 2, 3, 4]
const verse = excerpt(take, 1, 3)
