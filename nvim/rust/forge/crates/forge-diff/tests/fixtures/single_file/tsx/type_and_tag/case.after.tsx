function Item({ text }: { text: string }) {
  return <li>{text}</li>
}

export function Results<Entry>({ items, label }: {
  items: Entry[]
  label: (item: Entry) => string
}) {
  return <ul>{items.map(item => <Item key={label(item)} text={label(item)} />)}</ul>
}
