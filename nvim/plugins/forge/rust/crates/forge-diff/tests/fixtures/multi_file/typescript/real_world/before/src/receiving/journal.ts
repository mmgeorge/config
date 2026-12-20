import type { Decision, JournalFactory, Sink, Source, Ticket } from "./contracts.ts"

const inspectEntries = Symbol("inspectEntries")

/** A bay log owns its sequence numbers and preserves every inspection attempt. */
export abstract class BayLog<Entry extends { ticket: Ticket }> implements Source<Entry>, Sink<Entry> {
  static readonly medium: string = "memory"
  protected readonly entries: Entry[] = []
  readonly bay: string
  #closed = false

  protected constructor(bay: string) {
    this.bay = bay
  }

  /** Get the number of completed attempts. */
  get size(): number {
    return this.entries.length
  }

  /** Record a completed inspection unless this shift has ended. */
  write(entry: Entry): void {
    if (this.#closed) throw new Error(`Bay ${this.bay} has closed`)
    this.validate(entry)
    this.entries.push(entry)
  }

  /** Reject entries that violate the journal's ordering policy. */
  protected abstract validate(entry: Entry): void

  /** Get a detached list so further appends leave a printed shift unchanged. */
  snapshot(): readonly Entry[] {
    return this.entries.slice()
  }

  /** Walk matching attempts from oldest to newest. */
  *[inspectEntries](ticket: Ticket): IterableIterator<Entry> {
    for (const entry of this.entries) {
      if (entry.ticket === ticket) yield entry
    }
  }

  /** End the shift while leaving reports available. */
  [Symbol.dispose](): void {
    this.#closed = true
  }
}

/** A released ticket cannot be inspected again in the same journal. */
export class InspectionLog extends BayLog<Decision> {
  static override readonly medium = "receiving desk"
  static readonly #labels = new Map<string, string>()
  private readonly finished = new Set<Ticket>()
  #operator = "Unassigned"

  static {
    this.#labels.set("held", "Quarantine")
    this.#labels.set("released", "Stock")
  }

  constructor(bay: string)
  constructor(bay: string, operator: string)
  constructor(bay: string, operator?: string) {
    super(bay)
    if (operator !== undefined) this.operator = operator
  }

  /** Get the current inspector's badge name. */
  public get operator(): string {
    return this.#operator
  }

  /** Reject blank badge names when the bay changes hands. */
  public set operator(value: string) {
    const name = value.trim()
    if (name.length === 0) throw new Error("Badge name is required")
    this.#operator = name
  }

  /** Get the destination label used by the warehouse printer. */
  static destination(decision: Decision): string {
    return this.#labels.get(decision.kind) ?? decision.kind
  }

  /** Mark released tickets after the base journal accepts the entry. */
  override write(entry: Decision): void {
    super.write(entry)
    if (entry.kind === "released") this.finished.add(entry.ticket)
  }

  /** Find the latest attempt by ticket or the entry at a zero-based offset. */
  find(ticket: Ticket): Decision | undefined
  find(offset: number): Decision | undefined
  find(key: Ticket | number): Decision | undefined {
    if (typeof key === "number") return this.entries.at(key)
    return this.entries.findLast(entry => entry.ticket === key)
  }

  /** Format each attempt with a one-based sequence number for the operator. */
  readonly label = (entry: Decision, index: number): string =>
    `${this.bay}/${index + 1} · ${entry.ticket} → ${InspectionLog.destination(entry)}`

  /** Get an audit trail for an individual ticket. */
  history(ticket: Ticket): readonly Decision[] {
    return Array.from(this[inspectEntries](ticket))
  }

  /** Stream a shift snapshot, preserving order while another operator signs in. */
  async *[Symbol.asyncIterator](): AsyncGenerator<string> {
    const labels = this.snapshot().map(this.label)
    for (const label of labels) yield label
  }

  /** Check that a ticket still belongs in the receiving queue. */
  protected override validate(entry: Decision): void {
    if (this.finished.has(entry.ticket)) this.#duplicate(entry.ticket)
  }

  /** Identify the bay holding the original release. */
  #duplicate(ticket: Ticket): never {
    throw new Error(`${ticket} was already released at ${this.bay}`)
  }
}

/** Open a new log using a constructable journal supplied by the desk. */
export function journalOpen<Entry, Journal extends Sink<Entry> & Source<Entry>>(
  Factory: JournalFactory<Entry, Journal>,
  bay: string,
): Journal {
  if (bay.trim().length === 0) throw new RangeError(`Missing bay for ${Factory.medium}`)
  return new Factory(bay)
}
