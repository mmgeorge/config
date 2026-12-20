/** Remove high frequencies. */
function highPass(hz: number): boolean {
  return hz < 240
}

/** Remove low frequencies. */
function lowPass(hz: number): boolean {
  return hz > 900
}

const bands = [80, 440, 1200]
const bass = bands.filter(highPass)
const treble = bands.filter(lowPass)
