import { required } from "../catalogue.js"

const registry = new WeakMap()
const topic = "custody"

/** Keep external observers from rewriting the signed handover record. */
export function custodyCreate(name, { now = Date.now } = {}) {
  const desk = required(name, "desk")
  const accepted = new Map()
  const observers = new Set()

  /** Read an entry from this desk, where serial numbers are local to the depot. */
  function find(code) {
    return accepted.get(code)
  }

  /** Publish a completed transaction to a snapshot of the current listeners. */
  function publish(entry) {
    for (const observer of [...observers]) observer(entry)
  }

  const ledger = {
    desk,
    find,
    [topic]: "inbound",
    get size() {
      return accepted.size
    },
    /** Register a listener and provide an unsubscribe callback. */
    subscribe(listener) {
      observers.add(listener)
      return () => observers.delete(listener)
    },
    /** Sign one entry per sealed crate, in scanner order. */
    receive(crate, courier) {
      if (!crate.sealed) throw new Error(`Open crate ${crate.code}`)
      if (find(crate.code)) throw new Error(`Duplicate arrival ${crate.code}`)
      const entry = Object.freeze({
        code: crate.code,
        courier: required(courier, "courier"),
        weight: crate.weight,
        received: now(),
        desk,
      })
      accepted.set(crate.code, entry)
      registry.set(crate, entry)
      publish(entry)
      return entry
    },
    /** Find all crates received during an inclusive shift interval. */
    *between(start, end) {
      for (const entry of accepted.values()) {
        if (entry.received >= start && entry.received <= end) yield entry
      }
    },
    /** Send a closed list so arrivals during transmission wait for the next batch. */
    async publish(send) {
      const batch = Array.from(accepted.values())
      for (const entry of batch) await send(entry)
      return batch.length
    },
    /** Stream a snapshot of the accepted deliveries in signing order. */
    async *[Symbol.asyncIterator]() {
      for (const entry of Array.from(accepted.values())) yield entry
    },
  }
  return Object.freeze(ledger)
}

/** Get the last receiving desk to sign for a physical crate. */
export const receiptFor = crate => registry.get(crate)

/** Create an independent departure queue keyed by destination. */
export const departuresCreate = function createQueue(destination) {
  const queue = new Map()

  /** Look up the active booking for one crate. */
  function find(code) {
    return queue.get(code)
  }

  return {
    destination,
    find,
    get size() {
      return queue.size
    },
    /** Reserve the crate until the destination signs the receipt. */
    send(crate) {
      if (!crate.sealed || find(crate.code)) throw new Error(`Cannot dispatch ${crate.code}`)
      queue.set(crate.code, crate)
    },
    /** Release the booking only at the designated desk. */
    receive({ code, desk }) {
      if (desk !== destination) return false
      return queue.delete(code)
    },
  }
}

/** Format a literal label while escaping tabs and newlines in interpolated values. */
export function label(parts, ...values) {
  return parts.reduce((text, part, index) => {
    const value = String(values[index] ?? "").replace(/[\t\r\n]+/gu, " ")
    return text + part + value
  }, "")
}
