/** Get the current recorder status. */
function statusText(active: boolean, armed: boolean): string {
  if (!active) return "idle"
  if (!armed) return "playing"
  return "recording"
}
