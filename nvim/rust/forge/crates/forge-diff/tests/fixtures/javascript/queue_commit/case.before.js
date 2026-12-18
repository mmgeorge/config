export async function approve(ticket, store, events) {
  if (!ticket.ready) return false
  const accepted = { ...ticket, status: 'accepted' }
  await events.emit('accepted', accepted)
  await store.save(accepted)
  return true
}
