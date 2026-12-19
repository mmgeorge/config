/** Publish a peak and refresh the display. */
function publish(peak: number, send: (peak: number) => void): void {
  if (peak >= 1) {
    send(peak)
  }
  send(0)
}
