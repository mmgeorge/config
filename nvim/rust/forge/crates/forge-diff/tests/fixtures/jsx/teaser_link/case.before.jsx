export function Feature({ story }) {
  return (
    <article>
      <h2><a href={story.url}>{story.title}</a></h2>
      <p>{story.summary}</p>
      <footer>
        <a href={story.url}>Read more</a>
      </footer>
    </article>
  )
}
