type Invoice = { subtotal: number, rebate: number }

export function Summary({ subtotal, rebate }: Invoice) {
  return (
    <footer>
      <span>Subtotal: {subtotal}</span>
      <Price amount={subtotal} discount={rebate} />
    </footer>
  )
}

function Price({ amount, discount }: { amount: number, discount: number }) {
  return discount > 0 && <strong>Due: {amount - discount}</strong>
}
