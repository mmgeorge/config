const pollSeconds = 20
const channels = ["front", "stage", "hall"]

/** Get the active channel for the current mix. */
function selected(index: number): string {
  return channels[index] ??
}
