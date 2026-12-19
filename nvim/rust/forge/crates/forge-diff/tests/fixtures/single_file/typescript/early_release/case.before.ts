/** Get the current recorder status. */
function statusText(active: boolean, armed: boolean): string {
  if (active) {
    if (armed) {
      return "recording"
    }
    return "playing"
  }
  return "idle"
}
