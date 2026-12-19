type Item = { name: string }

type First<T> = T extends [infer Head, ...unknown[]]
  ? Head
  : Item

type Fallback = First<[]>
