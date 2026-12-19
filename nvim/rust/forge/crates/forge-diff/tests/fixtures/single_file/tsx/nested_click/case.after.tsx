type Group = { id: string, rows: string[] }

export function Grid({ groups, pick }: {
  groups: Group[]
  pick: (group: string, row: string) => void
}) {
  return <main>{groups.map(section => (
    <div key={section.id}>
      {section.rows.map(row => (
        <button key={row} onClick={() => pick(section.id, row)}>{row}</button>
      ))}
    </div>
  ))}</main>
}
