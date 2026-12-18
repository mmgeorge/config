export function watch(stream, refresh, warn) {
  const poll = setInterval(refresh, 5000)
  const alarm = setTimeout(warn, 30000)
  stream.on('data', refresh)
  return () => {
    clearInterval(poll)
    stream.off('data', refresh)
  }
}
