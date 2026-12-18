export function Contacts({ team }) {
  return (
    <dl>
      <dt>Coordinator</dt>
      <dd>{team.lead.email}</dd>
      <dt>Office</dt>
      <dd>{team.phone}</dd>
    </dl>
  )
}
