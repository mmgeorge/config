import {
  useId,
  type JSX,
  type Key,
  type ReactNode
} from "react"

type ChoiceProps<Value extends string> = {
  legend: string
  options: readonly Value[]
  selected: Value
  onSelect: (value: Value) => void
  children: (value: Value) => ReactNode
}

/** A named column renders one cell for each item in a survey table. */
export type Column<Item> = {
  key: string
  heading: ReactNode
  render: (item: Item) => ReactNode
}

type TableProps<Item> = {
  caption: string
  rows: readonly Item[]
  columns: readonly Column<Item>[]
  rowKey: (item: Item) => Key
  empty: ReactNode
}

/** Show a native radio group with labels supplied by the caller. */
export function Choice<Value extends string>({
  legend,
  options,
  selected,
  onSelect,
  children,
}: ChoiceProps<Value>): JSX.Element {
  const group = useId()
  return (
    <fieldset>
      <legend>{legend}</legend>
      {options.map(value => (
        <label key={value} style={{ marginInlineEnd: "1rem" }}>
          <input
            type="radio"
            name={group}
            value={value}
            checked={value === selected}
            onChange={() => onSelect(value)}
          />
          {children(value)}
        </label>
      ))}
    </fieldset>
  )
}

/** Present a table with a persistent caption and a single empty-state row. */
export function SurveyTable<Item>({
  caption,
  rows,
  columns,
  rowKey,
  empty,
}: TableProps<Item>): JSX.Element {
  return (
    <table style={{ width: "100%", textAlign: "left", borderCollapse: "collapse" }}>
      <caption style={{ fontWeight: 600, textAlign: "left" }}>{caption}</caption>
      <thead>
        <tr>
          {columns.map(column => (
            <th
              key={column.key}
              scope="col"
            >{column.heading}</th>
          ))}
        </tr>
      </thead>
      <tbody>
        {rows.length === 0 && (
          <tr>
            <td colSpan={columns.length}>{empty}</td>
          </tr>
        )}
        {rows.map(row => (
          <tr key={rowKey(row)} style={{ borderTop: "1px solid #c8dddc" }}>
            {columns.map(column => (
              <td key={column.key} style={{ paddingBlock: "0.5rem" }}>{column.render(row)}</td>
            ))}
          </tr>
        ))}
      </tbody>
    </table>
  )
}
