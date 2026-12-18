type Status = { online: boolean, station: string }

export function Header({ online, station }: Status) {
  return <header>{station} {online ? <b>Live</b> : <i>Offline</i>}</header>
}
