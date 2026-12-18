type Status = { online: boolean, station: string }

export function Header({ online, station }: Status) {
  return <header>{station} <Badge online={online} /></header>
}

function Badge({ online }: { online: boolean }) {
  return online ? <b>Live</b> : <i>Offline</i>
}
