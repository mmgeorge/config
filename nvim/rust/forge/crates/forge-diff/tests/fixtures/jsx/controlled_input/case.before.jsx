export function Rename({ name, change }) {
  return (
    <fieldset>
      <input defaultValue={name} readOnly />
      <input defaultValue={name} onChange={change} />
    </fieldset>
  )
}
