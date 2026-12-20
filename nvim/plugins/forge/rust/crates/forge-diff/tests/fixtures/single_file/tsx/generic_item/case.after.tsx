type Props<Row> = {
  items: readonly Row[]
  label: (item: Row) => string
}

export function Summary<T>({ items, label }: Props<T>) {
  const captions = items.map(label)
  return <p>{captions.join(", ")}</p>
}
