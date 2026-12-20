export function Distance({ meters, compact }) {
  return compact
    ? <span><b>{meters}</b> <small>m</small></span>
    : <span><b>{meters}</b> <small>meters</small></span>
}
