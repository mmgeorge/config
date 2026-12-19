type Invoice = { subtotal: number, rebate: number }

export function Summary({ subtotal, rebate }: Invoice) {
  return (
    <footer>
      <span>Subtotal: {subtotal}</span>
      {rebate > 0 && <strong>Due: {subtotal - rebate}</strong>}
    </footer>
  )
}
