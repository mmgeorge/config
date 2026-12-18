export function route(prefix, codes) {
  const cleaned = codes.map(prefix => prefix.trim())
  return cleaned.map(code => prefix + code)
}
