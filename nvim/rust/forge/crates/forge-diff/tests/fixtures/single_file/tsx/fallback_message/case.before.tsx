type Results = { books: string[]; pending: boolean }

export function Shelf({ books, pending }: Results) {
  if (pending) return <p>📚 Recherche…</p>
  if (!books.length) return <p>📚 Aucun résultat</p>
  return <p>{books.join(" · ")}</p>
}
