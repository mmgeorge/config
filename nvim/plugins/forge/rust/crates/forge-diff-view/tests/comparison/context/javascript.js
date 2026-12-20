class Draft { quote() { return 0 } }
class Invoice {
  quote(items) {
    const prices = items.map(item => item.price)
    const subtotal = prices.reduce((a, b) => a + b, 0)
    if (!subtotal) return 0
    const rounded = Math.round(subtotal)
    return Math.max(rounded, 75)
  }
}
