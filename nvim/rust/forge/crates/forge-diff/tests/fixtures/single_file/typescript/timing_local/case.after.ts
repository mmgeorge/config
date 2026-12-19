/** Get a rounded delay for the master bus. */
function delay(tempo: number, beats: number, offset: number): number {
  const millis = duration(tempo, beats)
  return millis + offset
}

/** Get the closest whole number of milliseconds. */
function duration(tempo: number, beats: number): number {
  const elapsed = beats * 60 / tempo
  const millis = Math.round(elapsed * 1000)
  return millis
}
