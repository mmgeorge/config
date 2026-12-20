type Item = { name: string }

type First<T> = T extends [infer Item, ...unknown[]]
  ? Item
  : Item

type Fallback = First<[]>
