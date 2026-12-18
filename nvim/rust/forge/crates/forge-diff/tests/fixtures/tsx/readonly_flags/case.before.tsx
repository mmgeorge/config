type Draft = { id: string; name: string }

export function Editor({ draft }: { draft: Draft }) {
  return (
    <fieldset>
      <input defaultValue={draft.id} readOnly />
      <input defaultValue={draft.name} readOnly />
    </fieldset>
  )
}
