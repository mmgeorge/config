type Group = { id: string, rows: string[] }

export function Grid({ groups, pick }: {
  groups: Group[]
  pick: (group: string, row: string) => void
}) {
  return <main>{groups.map(group => (
    <div key={group.id}>
      {group.rows.map(row => (
        <button key={row} onClick={() => pick(group.id, row)}>{row}</button>
      ))}
    </div>
  ))}</main>
}
