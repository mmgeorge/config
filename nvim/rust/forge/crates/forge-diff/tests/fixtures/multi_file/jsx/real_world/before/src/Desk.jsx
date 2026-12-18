import React, { createContext, useContext, useMemo, useReducer } from "react"

const Dispatch = createContext(null)

/** Read the current selection and packing status without subscribing to form drafts. */
export const Desk = createContext(null)

/** Provide one shared packing list to the catalogue and the courier panel. */
export function DeskProvider({ collection, children }) {
  const [state, dispatch] = useReducer(reduce, collection, initialize)
  const desk = useMemo(() => {
    const selected = collection.find(work => work.accession === state.current)
    const packed = collection.filter(work => state.packed.has(work.accession))
    return { ...state, collection, selected, manifest: packed }
  }, [collection, state])

  return (
    <Dispatch.Provider value={dispatch}>
      <Desk.Provider value={desk}>{children}</Desk.Provider>
    </Dispatch.Provider>
  )
}

/** Read the current desk and fail early when the provider is missing. */
export function useDesk() {
  const value = useContext(Desk)
  if (value === null) throw new Error("Open a loan desk before selecting a work")
  return value
}

/** Get the dispatch function independently of selection changes. */
export function useDispatch() {
  const value = useContext(Dispatch)
  if (value === null) throw new Error("Open a loan desk before issuing commands")
  return value
}

/** Start with the first work selected and no signed packing slips. */
function initialize(collection) {
  return {
    current: collection[0]?.accession ?? null,
    packed: new Set(),
    approved: new Set(collection.filter(work => !work.needsReview).map(work => work.accession)),
    notes: new Map(),
  }
}

/** Require a signed condition report before packing a restricted work. */
function reduce(state, action) {
  const { accession } = action
  switch (action.type) {
    case "select":
      return { ...state, current: accession }
    case "approve": {
      const note = action.note.trim()
      if (!note) return state
      const approved = new Set(state.approved)
      const notes = new Map(state.notes)
      approved.add(accession)
      notes.set(accession, note)
      return { ...state, approved, notes }
    }
    case "pack": {
      if (!state.approved.has(accession)) return state
      const packed = new Set(state.packed)
      packed.add(accession)
      return { ...state, packed }
    }
    case "unpack": {
      const packed = new Set(state.packed)
      packed.delete(accession)
      return { ...state, packed }
    }
    default:
      throw new Error(`Unrecognized command ${action.type}`)
  }
}
