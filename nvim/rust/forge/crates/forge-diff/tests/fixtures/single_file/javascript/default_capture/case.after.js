const zoom = 2

export function viewport({ width, ratio = zoom }) {
  const scale = width * ratio
  return { width: scale, ratio }
}
