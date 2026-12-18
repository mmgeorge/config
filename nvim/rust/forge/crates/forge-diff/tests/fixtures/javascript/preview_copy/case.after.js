export function feeds(posts) {
  const visible = posts.filter(post => !post.hidden)
  const published = visible.filter(post => post.live)
  const preview = visible.filter(post => !post.live)
  return { published, preview }
}
