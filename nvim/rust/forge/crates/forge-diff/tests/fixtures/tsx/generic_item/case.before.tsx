type Props<T> = {
  items: readonly T[]
  label: (item: T) => string
}

export function Summary<T>({ items, label }: Props<T>) {
  const captions = items.map(label)
  return <p>{captions.join(", ")}</p>
}
