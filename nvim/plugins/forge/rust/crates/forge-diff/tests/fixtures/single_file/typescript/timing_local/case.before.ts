/** Get a rounded delay for the master bus. */
function delay(tempo: number, beats: number, offset: number): number {
  const seconds = beats * 60 / tempo
  const millis = Math.round(seconds * 1000)
  return millis + offset
}
