type Peak = { value: number, source: string }

/** Get the active readings. */
function active(peaks: Peak[]): Peak[] {
  return peaks.filter(peak => peak.value >= 0.75)
}
