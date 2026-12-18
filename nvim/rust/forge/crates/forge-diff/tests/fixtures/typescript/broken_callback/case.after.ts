function offset(page: number) {
  return page * 20
}

function normalize(values: number[]) {
  return values.map(value => Math.max(0, value))
}
