export function Entries({ current, next }) {
  return (
    <>
      <li>{current.name}</li>
      <li>{next.name}</li>
    </>
  )
}
