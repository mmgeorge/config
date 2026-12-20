import React, { Component, createRef } from "react"
import { Desk } from "./Desk.jsx"

/** Announce manifest changes and scroll to the most recently packed work. */
export default class Manifest extends Component {
  static contextType = Desk
  state = { expanded: true }
  list = createRef()

  /** Reveal the latest packed entry without moving the operator's keyboard focus. */
  componentDidUpdate(previous) {
    if (previous.latest === this.props.latest || !this.state.expanded) return
    const row = Array.from(this.list.current.children)
      .find(item => item.dataset.accession === this.props.latest)
    row?.scrollIntoView({ block: "nearest" })
  }

  /** Keep the list mounted only while the courier is reviewing it. */
  toggle = () => this.setState(({ expanded }) => ({ expanded: !expanded }))

  /** Show a concise list of the works the courier will receive. */
  render() {
    const { manifest } = this.context
    const { expanded } = this.state
    return (
      <aside>
        <h2>Courier manifest</h2>
        <p aria-live="polite">{manifest.length} packed</p>
        <button type="button" aria-expanded={expanded} onClick={this.toggle}>
          {expanded ? "Hide list" : "Show list"}
        </button>
        {expanded && (
          <ol ref={this.list}>
            {manifest.map(({ accession, title }) => (
              <li key={accession} data-accession={accession}>{title} · {accession}</li>
            ))}
          </ol>
        )}
      </aside>
    )
  }
}
