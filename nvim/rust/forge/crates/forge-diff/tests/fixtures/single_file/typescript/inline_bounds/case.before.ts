/** Get the first available frame. */
function lower(frame: number): number {
  return Math.max(frame, 0)
}

/** Get the last available frame. */
function upper(frame: number): number {
  return Math.min(frame, 239)
}

/** Get the cue range. */
function cue(start: number, end: number): [number, number] {
  return [lower(start), upper(end)]
}
