export function Inbox({ alerts }) {
  return (
    <aside>
      {alerts.length && <strong>{alerts.length}</strong>}
      {alerts.map(alert => <p key={alert.id}>{alert.text}</p>)}
    </aside>
  )
}
