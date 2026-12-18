const media = /\.(png|webp)$/i
export function previewable(path) {
  const base = path.split('?')[0]
  return media.test(base)
}
