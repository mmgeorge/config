function Idle() { return null }
function Session({ minutes }) {
  const started = minutes > 0
  if (!started) return <Idle />
  const label = minutes + " min"
  return (
    <progress value={minutes} max={75}>{label}</progress>
  )
}
