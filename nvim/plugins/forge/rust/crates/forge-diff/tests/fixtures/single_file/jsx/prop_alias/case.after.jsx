export function Cover({ title: heading, author }) {
  return (
    <article title={heading}>
      <h1>{heading}</h1>
      <p>{author.name}</p>
    </article>
  )
}
