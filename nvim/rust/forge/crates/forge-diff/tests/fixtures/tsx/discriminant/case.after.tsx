type State =
  | { kind: "loading" }
  | { kind: "ready"; text: string }
  | { kind: "failed"; reason: string }

export function Preview({ state }: { state: State }) {
  if (state.kind === "failed") return <p role="alert">{state.reason}</p>
  if (state.kind === "ready") return <p>{state.text}</p>
  return <p>Loading…</p>
}
