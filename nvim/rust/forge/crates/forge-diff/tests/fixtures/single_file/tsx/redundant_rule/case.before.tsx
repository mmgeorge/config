type Invoice = { paid: number; due: number }

export function Balance({ paid, due }: Invoice) {
  return (
    <aside>
      <p>Paid {paid}</p>
      <hr />
      <hr />
      <p>Due {due}</p>
    </aside>
  )
}
