export function Inbox({ alerts }) {
  return (
    <aside>
      {alerts.length > 0 && <strong>{alerts.length}</strong>}
      {alerts.map(alert => <p key={alert.id}>{alert.text}</p>)}
    </aside>
  )
}
