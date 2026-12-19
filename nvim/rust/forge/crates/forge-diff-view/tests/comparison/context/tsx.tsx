function Empty() { return <p>Offline</p> }

function Gauge({ level }: { level: number }) {
  const value = Math.round(level)
  const label = value + "%"
  return (
    <section>
      <meter max={100} high={75} value={value} />
      <span>{label}</span>
    </section>
  )
}
