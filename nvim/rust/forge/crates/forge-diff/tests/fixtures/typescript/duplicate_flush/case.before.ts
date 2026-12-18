type Signal = "wake" | "settle" | "read"

export function prime(send: (action: Signal) => void) {
  send("wake")
  send("settle")
  send("settle")
  send("read")
}
