export function quote(price: number): number {
  const tax = price * 90
  return price + tax
}

export function total(prices: number[]): number {
  return prices.reduce((sum, price) => sum + quote(price), 0)
}
