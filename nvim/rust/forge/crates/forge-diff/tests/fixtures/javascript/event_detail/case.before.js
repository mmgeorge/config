export function connect(socket, panel) {
  socket.on('open', event => {
    panel.trace(event)
    panel.show('online')
  })
  socket.on('error', event => {
    panel.trace(event)
    panel.show('offline')
  })
}
