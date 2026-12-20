export function Inbox({ unread }) {
  return (
    <header>
      {unread && <strong>{unread}</strong>}
      <a href="/inbox">Inbox</a>
    </header>
  )
}
