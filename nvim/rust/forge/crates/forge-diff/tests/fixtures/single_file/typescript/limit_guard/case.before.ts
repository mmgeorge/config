/** Publish a peak and refresh the display. */
function publish(peak: number, send: (peak: number) => void): void {
  send(peak)
  send(0)
}
