export function Inbox({ unread }) {
  return (
    <header>
      {unread > 0 && <strong>{unread}</strong>}
      <a href="/inbox">Inbox</a>
    </header>
  )
}
