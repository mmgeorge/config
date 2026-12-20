export function Rename({ name, change }) {
  return (
    <fieldset>
      <input defaultValue={name} readOnly />
      <input value={name} onChange={change} />
    </fieldset>
  )
}
