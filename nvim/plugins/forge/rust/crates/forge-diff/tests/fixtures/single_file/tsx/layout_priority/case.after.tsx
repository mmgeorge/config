type Panels = { edit: () => void; inspect: () => void }

export function Actions({ edit, inspect }: Panels) {
  return (
    <section>
      <button onClick={inspect}>Inspect</button>
      <button onClick={edit}>Edit</button>
      <a href="/help">Help</a>
    </section>
  )
}
