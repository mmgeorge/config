type State =
  | { kind: "loading" }
  | { kind: "ready"; text: string }

export function Preview({ state }: { state: State }) {
  if (state.kind === "ready") return <p>{state.text}</p>
  return <p>Loading…</p>
}
