/** Remove high frequencies. */
function lowPass(hz: number): boolean {
  return hz < 240
}

/** Remove low frequencies. */
function highPass(hz: number): boolean {
  return hz > 900
}

const bands = [80, 440, 1200]
const bass = bands.filter(lowPass)
const treble = bands.filter(highPass)
