export function route(depot, codes) {
  const cleaned = codes.map(prefix => prefix.trim())
  return cleaned.map(code => depot + code)
}
