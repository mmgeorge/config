export function Speed({ adjust }) {
  const step = 10
  return (
    <div>
      <button onClick={() => adjust(-step)}>Slower</button>
      <button onClick={() =>}>Faster</button>
    </div>
  )
}
