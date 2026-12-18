function tileWidth(columns: number) {
  return columns * 10
}

function Tile({ label }: { label: string }) {
  return <output title={label>{label}</output>
}
