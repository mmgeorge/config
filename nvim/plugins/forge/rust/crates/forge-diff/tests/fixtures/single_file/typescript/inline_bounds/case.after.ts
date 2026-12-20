/** Get the cue range. */
function cue(start: number, end: number): [number, number] {
  return [Math.max(start, 0), Math.min(end, 239)]
}
