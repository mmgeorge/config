export function Entries({ current, next }) {
  return (
    <ul>
      <li>{current.name}</li>
      <li>{next.name}</li>
    </ul>
  )
}
