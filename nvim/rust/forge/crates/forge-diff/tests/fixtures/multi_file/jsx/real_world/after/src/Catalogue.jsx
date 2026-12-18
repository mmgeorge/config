import React, {
  Fragment,
  forwardRef,
  memo,
  useDeferredValue,
  useId,
  useImperativeHandle,
  useMemo,
  useRef,
  useState,
} from "react"
import { matches } from "./collection.js"
import { useDesk, useDispatch } from "./Desk.jsx"

/** Keep the search field focused when the operator clears a filter. */
const Search = forwardRef(function Search({ value, onChange, ...props }, ref) {
  const input = useRef(null)
  const id = useId()
  useImperativeHandle(ref, () => ({
    clear() {
      onChange("")
      input.current?.focus()
    },
    select() {
      input.current?.select()
    },
  }), [onChange])

  return (
    <label htmlFor={id}>
      Find a work
      <input
        {...props}
        ref={input}
        id={id}
        type="search"
        value={value}
        onChange={event => onChange(event.currentTarget.value)}
      />
    </label>
  )
})

/** Keep an unchanged work card available while its siblings change selection. */
const WorkCard = memo(function WorkCard({ work, current, packed }) {
  const dispatch = useDispatch()
  const { accession, title, artist } = work
  return (
    <li>
      <button
        type="button"
        aria-pressed={current}
        onClick={() => dispatch({ type: "select", accession })}
      >
        <strong>{title}</strong> · {artist}
      </button>
      <small> {accession} {packed && <span aria-label="Packed">✓</span>}</small>
    </li>
  )
})

/** Group search matches by gallery and preserve the original catalogue order. */
export default function Catalogue() {
  const { collection, packed, current } = useDesk()
  const [query, setQuery] = useState("")
  const search = useRef(null)
  const term = useDeferredValue(query)
  const groups = useMemo(() => groupByGallery(collection, term), [collection, term])

  return (
    <section aria-label="Catalogue">
      <Search ref={search} value={query} onChange={setQuery} placeholder="Cour nord, 雪, PA-1932…" />
      <button type="button" onClick={() => search.current?.clear()}>Clear</button>
      <div aria-busy={term !== query}>
        {groups.length === 0 && <p role="status">No works match “{query}”.</p>}
        {groups.map(([gallery, works]) => (
          <Fragment key={gallery}>
            <h2>{gallery}</h2>
            <ul>
              {works.map(work => (
                <WorkCard
                  key={work.accession}
                  work={work}
                  current={work.accession === current}
                  packed={packed.has(work.accession)}
                />
              ))}
            </ul>
          </Fragment>
        ))}
      </div>
    </section>
  )
}

/** Group work cards without reordering the catalogue. */
function groupByGallery(collection, term) {
  const galleries = new Map()
  for (const work of collection) {
    if (!matches(work, term)) continue
    const group = galleries.get(work.gallery) ?? []
    group.push(work)
    galleries.set(work.gallery, group)
  }
  return Array.from(galleries)
}
