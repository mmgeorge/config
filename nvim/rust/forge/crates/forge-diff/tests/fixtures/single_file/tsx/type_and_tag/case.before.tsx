function Item({ text }: { text: string }) {
  return <li>{text}</li>
}

export function Results<Item>({ items, label }: {
  items: Item[]
  label: (item: Item) => string
}) {
  return <ul>{items.map(item => <Item key={label(item)} text={label(item)} />)}</ul>
}
