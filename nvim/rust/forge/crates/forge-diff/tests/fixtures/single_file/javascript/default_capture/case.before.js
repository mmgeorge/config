const scale = 2

export function viewport({ width, ratio = scale }) {
  const scale = width * ratio
  return { width: scale, ratio }
}
