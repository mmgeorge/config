import {
  forwardRef,
  useActionState,
  useEffect,
  useId,
  useImperativeHandle,
  useRef,
  useState,
  type JSX,
} from "react"
import { createPortal, useFormStatus } from "react-dom"
import type { Station } from "./observations"

type Editor = {
  /** Open the dialog and focus the note field. */
  open: () => void
}

type Receipt =
  | { kind: "empty" }
  | { kind: "invalid", message: string }
  | { kind: "saved", message: string }

type EntryProps = {
  station: Station
  onSave: (note: string) => void
}

/** Keep draft text available if the operator dismisses the dialog. */
const NoteEditor = forwardRef<Editor, EntryProps>(function NoteEditor({ station, onSave }, ref): JSX.Element {
  const heading = useId()
  const modal = useRef<HTMLDialogElement>(null)
  const field = useRef<HTMLTextAreaElement>(null)
  const [draft, draftChange] = useState("")
  const [receipt, submit] = useActionState<Receipt, FormData>((previous, fields) => {
    const note = fields.get("note")
    if (typeof note !== "string" || note.trim() === "") {
      return { kind: "invalid", message: "Enter a note before saving." }
    }
    if (previous.kind === "saved" && previous.message === note.trim()) {
      return { kind: "invalid", message: "This note was just saved." }
    }
    onSave(note.trim())
    draftChange("")
    modal.current?.close()
    return { kind: "saved", message: note.trim() }
  }, { kind: "empty" })

  useImperativeHandle(ref, () => ({
    open() {
      modal.current?.showModal()
      field.current?.focus()
    },
  }), [])

  return createPortal(
    <dialog ref={modal} aria-labelledby={heading}>
      <h2 id={heading}>Handover · {station.name}</h2>
      <form action={submit}>
        <label>
          Note
          <textarea
            name="note"
            ref={field}
            value={draft}
            onChange={event => draftChange(event.currentTarget.value)}
          />
        </label>
        {receipt.kind === "invalid" && <p role="alert">{receipt.message}</p>}
        <Submit />
        <button type="button" onClick={() => modal.current?.close()}>Cancel</button>
      </form>
    </dialog>,
    document.body,
  )
})

/** Save session notes separately for each station in this browser tab. */
export function Handover({ station }: { station: Station }): JSX.Element {
  const editor = useRef<Editor>(null)
  const key = `tideline/${station.id}/handover`
  const [note, save] = useState(() => sessionStorage.getItem(key) ?? "")
  useEffect(() => {
    if (note.length > 0) sessionStorage.setItem(key, note)
  }, [key, note])

  return (
    <aside>
      <h2>Handover · {station.name}</h2>
      <p aria-live="polite">{note || "No handover note for this station."}</p>
      <button type="button" onClick={() => editor.current?.open()}>Write a note</button>
      <NoteEditor ref={editor} station={station} onSave={save} />
    </aside>
  )
}

/** Prevent a repeat submission while the parent form is pending. */
function Submit(): JSX.Element {
  const { pending } = useFormStatus()
  return <button type="submit" disabled={pending}>{pending ? "Saving…" : "Save note"}</button>
}
