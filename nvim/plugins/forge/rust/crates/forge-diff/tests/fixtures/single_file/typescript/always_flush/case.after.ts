/** Flush pending changes at each queue boundary. */
function apply(queued: boolean, flush: () => void, refresh: () => void): void {
  flush()
  refresh()
  flush()
}
