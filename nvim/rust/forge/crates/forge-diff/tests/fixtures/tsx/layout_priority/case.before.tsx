type Panels = { edit: () => void; inspect: () => void }

export function Actions({ edit, inspect }: Panels) {
  return (
    <section>
      <button onClick={edit}>Edit</button>
      <button onClick={inspect}>Inspect</button>
      <a href="/help">Help</a>
    </section>
  )
}
