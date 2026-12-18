import { accessionNumber, required } from "../catalogue.js"

const footprint = Symbol("footprint")
const serials = new WeakMap()
let nextSerial = 1

/** A crate keeps a private packing order until the courier signs the seal. */
export default class Crate {
  static #types = new Map()
  static unit = "kg"
  #manifest = new Map()
  #seal = null
  #limit
  tags = new Set()

  static {
    this.register("travel", this)
  }

  /** Associate a transport code with a crate constructor. */
  static register(code, Factory) {
    if (Crate.#types.has(code)) throw new Error(`Duplicate crate type ${code}`)
    Crate.#types.set(code, Factory)
  }

  /** Create the carrier's requested crate and assign its depot. */
  static create({ type = "travel", depot, ...options }) {
    const Factory = Crate.#types.get(type)
    if (Factory === undefined) throw new RangeError(`Unknown crate type ${type}`)
    return new Factory(depot, options)
  }

  /** Get the registered packing profiles. */
  static get types() {
    return Array.from(Crate.#types.keys())
  }

  constructor(depot, { limit = 90, tags = [] } = {}) {
    this.depot = required(depot, "depot")
    this.limit = limit
    this.tags = new Set(tags)
    serials.set(this, nextSerial++)
  }

  /** List the packed works in loading order. */
  *[Symbol.iterator]() {
    yield* this.#manifest.values()
  }

  /** Get the total packed weight before tare. */
  get weight() {
    return Array.from(this.#manifest.values()).reduce((total, work) => total + work.kilos, 0)
  }

  /** Get the carrier's maximum load in kilograms. */
  get limit() {
    return this.#limit
  }

  /** Refuse a new limit that would invalidate the current manifest. */
  set limit(value) {
    this.#requireOpen()
    if (!Number.isFinite(value) || value <= 0 || value < this.weight) {
      throw new RangeError("Crate capacity is below the packed weight")
    }
    this.#limit = value
  }

  /** Get the manifest code assigned at the depot. */
  get code() {
    return `${this.depot}-${serials.get(this)}`
  }

  /** Report whether a courier has accepted this crate. */
  get sealed() {
    return this.#seal !== null
  }

  /** Reserve a slot for an object on the shipping list. */
  add({ accession, kilos, ...packing }) {
    this.#requireOpen()
    const id = accessionNumber(accession)
    if (this.#manifest.has(id)) throw new Error(`Already packed ${id}`)
    this.#checkWeight(id, kilos)
    this.#manifest.set(id, Object.freeze({ ...packing, accession: id, kilos }))
    return this
  }

  /** Reject a measurement before updating the manifest. */
  #checkWeight(id, kilos) {
    if (!Number.isFinite(kilos) || kilos <= 0 || this.weight + kilos > this.limit) {
      throw new RangeError(`Invalid weight for ${id}`)
    }
  }

  /** Reserve a numbered seal once all items are packed. */
  seal(code) {
    this.#requireOpen()
    if (this.#manifest.size === 0) throw new Error("Cannot seal an empty crate")
    this.#seal = required(code, "seal")
    return this.#seal
  }

  /** Keep the weight calculation available to the label callback. */
  [footprint]() {
    return `${this.weight.toFixed(1)} / ${this.limit} ${Crate.unit}`
  }

  /** Produce a printable card even when passed as an unbound callback. */
  label = () => `${this.code} · ${this[footprint]()} · ${this.#seal ?? "open"}`

  /** Prevent changes after the chain of custody starts. */
  #requireOpen() {
    if (this.sealed) throw new Error(`Seal ${this.#seal} is already in use`)
  }
}

/** A buffered crate requires a humidity target for each compartment. */
export class ClimateCrate extends Crate {
  static {
    Crate.register("climate", this)
  }

  #range = [42, 54]

  /** Refuse packing instructions outside this transport profile. */
  add(work) {
    const [low, high] = this.#range
    if (!Number.isFinite(work.humidity) || work.humidity < low || work.humidity > high) {
      throw new RangeError(`Humidity must be ${low}–${high}%`)
    }
    return super.add(work)
  }

  /** Append the humidity range to the standard load label. */
  [footprint]() {
    return `${super[footprint]()} · RH ${this.#range.join("–")}%`
  }
}

/** Create a depot-local crate class that stamps the courier on every card. */
export function courierProfile(Base, courier) {
  const company = required(courier, "courier")
  return class CourierCrate extends Base {
    /** Prefix the same weight report with the contracted carrier. */
    [footprint]() {
      return `${company} · ${super[footprint]()}`
    }
  }
}
