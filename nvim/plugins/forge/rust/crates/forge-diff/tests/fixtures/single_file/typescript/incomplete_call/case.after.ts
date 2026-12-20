export function describe(labels: string[]) {
  const title = labels.join(" · ")
  const count = labels.length
  return { title, count, visible: count > 0 }
}
