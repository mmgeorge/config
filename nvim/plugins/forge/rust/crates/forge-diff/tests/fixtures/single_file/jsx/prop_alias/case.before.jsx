export function Cover({ title: name, author }) {
  return (
    <article title={name}>
      <h1>{name}</h1>
      <p>{author.name}</p>
    </article>
  )
}
