function amount(x: number) {
  const base = x + 1
  emit(x)
  emit(x)
  return total(base, x)
}
