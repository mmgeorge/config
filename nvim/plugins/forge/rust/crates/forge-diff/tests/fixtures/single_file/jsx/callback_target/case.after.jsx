export function Pager({ page, go }) {
  return (
    <nav>
      <button onClick={() => go(page - 1)}>Back</button>
      <button onClick={() => go(page + 1)}>Next</button>
    </nav>
  )
}
