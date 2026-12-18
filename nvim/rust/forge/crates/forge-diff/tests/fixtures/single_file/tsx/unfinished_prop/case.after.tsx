function tileWidth(columns: number) {
  return columns * 20
}

function Tile({ label }: { label: string }) {
  return <output title={label}>{label}</output>
}
