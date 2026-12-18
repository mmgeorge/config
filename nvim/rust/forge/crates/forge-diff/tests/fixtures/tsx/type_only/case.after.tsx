import { type MouseEvent, useState } from "react"

export function Pin() {
  const [left, setLeft] = useState(0)
  function track(event: MouseEvent<HTMLButtonElement>) {
    setLeft(event.clientX)
  }
  return <button onClick={track}>{left}</button>
}
