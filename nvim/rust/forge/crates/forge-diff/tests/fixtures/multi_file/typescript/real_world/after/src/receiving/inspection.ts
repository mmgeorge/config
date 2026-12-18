import type {
  Cargo,
  Corrections,
  Decision,
  Evidence,
  Handlers,
  Line,
  Manifest,
  ResultOf,
  Rule,
  Tally,
} from "./contracts.ts"

/** Require a cold-chain measurement only when at least one product needs it. */
export const coldChain: Rule = Object.assign(
  (manifest: Manifest, evidence: Evidence): "temperature" | undefined => {
    if (evidence.degrees !== undefined && evidence.degrees <= 5) return undefined
    for (const [, , handling] of lines(manifest.cargo)) {
      if (handling === "chilled") return "temperature"
    }
    return undefined
  },
  { title: "Chilled goods require a reading at or below 5 °C" },
)

/** Inspect nested cartons, rejecting the entire delivery if a seal is broken. */
export default function inspect(
  manifest: Manifest,
  evidence: Evidence,
  rules: readonly Rule[] = [coldChain],
): Decision {
  const { ticket, cargo } = manifest
  const broken = new Set<string>()
  const accepted = new Map<string, number>()
  let grams = 0

  /** Count each physical product once, even when the same SKU appears in several cartons. */
  function visit(items: readonly Cargo[]): void {
    for (const item of items) {
      if (item.kind === "carton") {
        if (evidence.damaged.has(item.seal)) broken.add(item.seal)
        visit(item.contents)
        continue
      }
      const { product: { sku, weight }, units } = item
      if (Number.isSafeInteger(units) === false || units <= 0) {
        throw new RangeError(`Invalid quantity for ${sku}`)
      }
      accepted.set(sku, (accepted.get(sku) ?? 0) + units)
      grams += weight * units
    }
  }

  visit(cargo)
  if (broken.size > 0) {
    return { kind: "held", ticket, reason: "broken seal", seals: [...broken] }
  }
  if (accepted.size === 0) {
    return { kind: "held", ticket, reason: "empty load", seals: [] }
  }
  for (const rule of rules) {
    const reason = rule(manifest, evidence)
    if (reason) return { kind: "held", ticket, reason, seals: [] }
  }

  const tally: Tally = Object.fromEntries(accepted)
  return { kind: "released", ticket, accepted: tally, grams }
}

/** Enumerate products while carrying the path of enclosing seals. */
export function* lines(
  items: readonly Cargo[],
  ...path: string[]
): Generator<Line, void, undefined> {
  for (const item of items) {
    if (item.kind === "carton") {
      yield* lines(item.contents, ...path, item.seal)
    } else {
      const { product, units } = item
      yield [product.sku, units, product.handling, ...path]
    }
  }
}

/** Apply corrections without changing the original ticket. */
export function amend(manifest: Manifest, changes: Corrections): Manifest {
  return { ...manifest, ...changes, ticket: manifest.ticket }
}

/** Identify deliveries whose stock can enter the available balance. */
export function released(decision: Decision): decision is ResultOf<"released"> {
  return decision.kind === "released"
}

/** Require a successful inspection before a forklift operator can claim the load. */
export function requireRelease(decision: Decision): asserts decision is ResultOf<"released"> {
  if (decision.kind === "held") {
    throw new Error(`${decision.ticket} held for ${decision.reason}`)
  }
}

/** Dispatch a domain event to a caller with handlers for both outcomes. */
export function notify<Result>(decision: Decision, handlers: Handlers<Result>): Result {
  if (released(decision)) return handlers.onReleased(decision)
  return handlers.onHeld(decision)
}
