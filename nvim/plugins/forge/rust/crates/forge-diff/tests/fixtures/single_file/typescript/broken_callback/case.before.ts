function offset(page: number) {
  return page * 10
}

function normalize(values: number[]) {
  return values.map(value => Math.max(0, value)
}
