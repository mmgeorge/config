import React, {
  useEffect,
  useId,
  useRef,
  useState
} from "react"
import { createPortal } from "react-dom"
import { useDesk, useDispatch } from "./Desk.jsx"

/** Supply the selected work and reset any local draft when selection changes. */
function withSelection(Panel) {
  /** Isolate the empty catalogue from child components that require a work. */
  function Selection(props) {
    const { selected } = useDesk()
    if (!selected) return <p>No work has been selected.</p>
    return <Panel {...props} key={selected.accession} work={selected} />
  }

  Selection.displayName = `Selection(${Panel.displayName ?? Panel.name})`
  return Selection
}

/** Present the condition summary and a packing command for the active work. */
export const Condition = withSelection(function ConditionPanel({ work, children }) {
  const { approved, packed, notes } = useDesk()
  const dispatch = useDispatch()
  const [editing, edit] = useState(false)
  const { accession } = work
  const ready = approved.has(accession)
  const loaded = packed.has(accession)

  return (
    <article>
      <h2>{work.title}</h2>
      <p>{work.artist} · {work.gallery}</p>
      {children(work.packing)}
      {notes.has(accession) && <blockquote>{notes.get(accession)}</blockquote>}
      {ready ? (
        <button
          type="button"
          onClick={() => dispatch({ type: loaded ? "unpack" : "pack", accession })}
        >
          {loaded ? "Remove from manifest" : "Add to manifest"}
        </button>
      ) : (
        <button type="button" onClick={() => edit(true)}>Review condition</button>
      )}
      {editing && (
        <ApprovalDialog
          work={work}
          onCancel={() => edit(false)}
          onApprove={note => {
            dispatch({ type: "approve", accession, note })
            edit(false)
          }}
        />
      )}
    </article>
  )
})

/** Capture the conservator's assessment before releasing the work. */
function ApprovalDialog({ work, onApprove, onCancel }) {
  const dialog = useRef(null)
  const heading = useId()
  const [note, update] = useState("")

  useEffect(() => {
    const element = dialog.current
    element.showModal()
    return () => element.close()
  }, [])

  /** Keep the dialog open for an empty or whitespace-only assessment. */
  function submit(event) {
    event.preventDefault()
    if (note.trim()) onApprove(note.trim())
  }

  return createPortal(
    <dialog ref={dialog} onCancel={onCancel} aria-labelledby={heading}>
      <h2 id={heading}>Review · {work.title}</h2>
      <form onSubmit={submit}>
        <label>
          Condition on release
          <textarea required value={note} onChange={({ target }) => update(target.value)} />
        </label>
        <button type="submit" disabled={!note.trim()}>Approve</button>
        <button type="button" onClick={onCancel}>Cancel</button>
      </form>
    </dialog>,
    document.body,
  )
}
