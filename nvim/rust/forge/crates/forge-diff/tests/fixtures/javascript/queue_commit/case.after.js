export async function approve(ticket, store, events) {
  if (!ticket.ready) return false
  const accepted = { ...ticket, status: 'accepted' }
  await store.save(accepted)
  await events.emit('accepted', accepted)
  return true
}
