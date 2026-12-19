export function Speed({ adjust }) {
  const step = 20
  return (
    <div>
      <button onClick={() => adjust(-step)}>Slower</button>
      <button onClick={() => adjust(step)}>Faster</button>
    </div>
  )
}
