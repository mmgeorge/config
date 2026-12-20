/** Flush pending changes at each queue boundary. */
function apply(queued: boolean, flush: () => void, refresh: () => void): void {
  if (queued) {
    flush()
  }
  refresh()
  flush()
}
