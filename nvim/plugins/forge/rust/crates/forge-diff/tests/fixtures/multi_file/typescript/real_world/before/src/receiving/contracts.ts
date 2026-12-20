import type { Handling, Product } from "../model.ts"

/** The printed code ties one receiving bay to a numbered consignment. */
export type Ticket = `${Uppercase<string>}-${number}`

/** A single delivery may contain smaller sealed cartons. */
export type Cargo =
  | { kind: "item", product: Product, units: number }
  | { kind: "carton", seal: string, contents: readonly Cargo[] }

/** A signed delivery awaiting inspection. */
export interface Manifest {
  readonly ticket: Ticket
  readonly supplier: string
  readonly cargo: readonly Cargo[]
  readonly labels?: Readonly<Record<`x-${string}`, string>>
}

/** Units accepted or isolated during inspection, by product code. */
export interface Tally {
  [sku: string]: number
}

/** Fields the inspector can correct before releasing a manifest. */
export type Corrections = {
  -readonly [Field in Exclude<keyof Manifest, "ticket">]?: Manifest[Field]
}

/** Reasons for withholding stock until a supervisor reviews it. */
export type HoldReason = "broken seal" | "temperature" | "empty load"

/** Each decision carries the evidence available at that stage. */
export type Decision =
  | { kind: "released", ticket: Ticket, accepted: Tally, grams: number }
  | { kind: "held", ticket: Ticket, reason: HoldReason, seals: readonly string[] }

/** Select the payload for one branch of an inspection result. */
export type ResultOf<Kind extends Decision["kind"]> = Extract<Decision, { kind: Kind }>

/** A sink accepts decisions but never reads them back. */
export interface Sink<in Entry> {
  /** Save an entry in arrival order. */
  write(entry: Entry): void
}

/** A source exposes only values from a completed inspection. */
export interface Source<out Entry> {
  /** Get a consistent view of the current entries. */
  snapshot(): readonly Entry[]
}

/** The reporting adapter can create an empty journal for each receiving bay. */
export interface JournalFactory<Entry, Journal extends Source<Entry> & Sink<Entry>> {
  /** Create an independent journal. */
  new (bay: string): Journal
  readonly medium: string
}

/** A named policy can withhold a delivery by giving a reason. */
export interface Rule {
  (manifest: Manifest, evidence: Evidence): HoldReason | undefined
  readonly title: string
}

/** Measurements and physical observations from the receiving bay. */
export interface Evidence {
  readonly damaged: ReadonlySet<string>
  readonly degrees?: number
}

/** Per-decision callbacks preserve the specific branch in the argument. */
export type Handlers<Result> = {
  [Kind in Decision["kind"] as `on${Capitalize<Kind>}`]: (decision: ResultOf<Kind>) => Result
}

/** A row on the receiving sheet, including its enclosing seals from outside in. */
export type Line = readonly [
  sku: string,
  units: number,
  handling: Handling,
  ...seals: string[],
]

/** Read the element type produced by a synchronous or asynchronous feed. */
export type FeedEntry<Feed> =
  Feed extends AsyncIterable<infer Entry> ? Awaited<Entry>
  : Feed extends Iterable<infer Entry> ? Entry
  : never

/** Keep the supplier and ticket visible when an inspector expands a row. */
export type LineWithOrigin = Pick<Manifest, "supplier" | "ticket"> & { line: Line }
