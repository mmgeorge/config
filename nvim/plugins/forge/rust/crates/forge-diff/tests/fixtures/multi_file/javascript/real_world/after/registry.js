import { calendarDate, required } from "./catalogue.js"
import {
  compareInspections,
  displayConditions,
  inspection,
  loanWindow,
  overlaps,
  reviewConditions,
} from "./conservation.js"

export class LoanRegistry {
  #catalogue
  #loans = new Map()
  #journal = []
  #nextNumber = 1

  constructor(catalogue) {
    this.#catalogue = catalogue
  }

  get(id) {
    const record = this.#loans.get(id)
    if (!record) throw new Error(`Unknown loan ${id}`)
    return record
  }

  *loans({ partner, status, accession } = {}) {
    for (const loan of this.#loans.values()) {
      if (partner && loan.borrower.code !== partner) continue
      if (status && loan.status !== status) continue
      if (accession && loan.work.accession !== accession) continue
      yield loan
    }
  }

  *history({ id, after = 0 } = {}) {
    if (!Number.isSafeInteger(after) || after < 0) {
      throw new RangeError("Invalid journal position")
    }
    const end = this.#journal.length
    for (let index = after; index < end; index += 1) {
      const event = this.#journal[index]
      if (!id || event.loan.id === id) yield event
    }
  }

  propose({ accession, partner, exhibition, start, end, conditions }) {
    const work = this.#catalogue.work(accession)
    const borrower = this.#catalogue.partner(partner)
    const window = loanWindow(start, end)
    const record = {
      id: `LN-${String(this.#nextNumber).padStart(5, "0")}`,
      status: "proposed",
      exhibition: required(exhibition, "exhibition"),
      conditions: displayConditions(conditions),
      work,
      borrower,
      window,
    }
    this.#nextNumber += 1
    return this.#record("submitted", record)
  }

  *concerns(id) {
    const { work, borrower, window, conditions } = this.get(id)
    if (borrower.accreditedUntil < window.end) {
      yield `Accreditation expires on ${borrower.accreditedUntil}`
    }

    yield* reviewConditions(work, window, conditions)
    for (const other of this.loans({ accession: work.accession })) {
      if (other.id === id || !["approved", "away"].includes(other.status)) continue
      if (overlaps(window, other.window)) {
        yield `Reserved for ${other.exhibition} (${other.id})`
      }
    }
  }

  approve(id, registrar) {
    const loan = this.#expect(id, "proposed")
    const concerns = [...this.concerns(id)]
    if (concerns.length) throw new Error(concerns.join("\n"))
    return this.#record("approved", {
      ...loan,
      status: "approved",
      approvedBy: required(registrar, "registrar"),
    })
  }

  cancel(id, reason) {
    const loan = this.#expect(id, "proposed", "approved")
    return this.#record("cancelled", {
      ...loan,
      status: "cancelled",
      reason: required(reason, "cancellation reason"),
    })
  }

  dispatch(id, report) {
    const loan = this.#expect(id, "approved")
    const outbound = inspection(report)
    if (outbound.date < loan.window.start || outbound.date > loan.window.end) {
      throw new Error(`Dispatch outside the approved dates for ${id}`)
    }

    for (const previous of this.loans({ accession: loan.work.accession })) {
      if (previous.status === "away") throw new Error(`Still away on ${previous.id}`)
      if (previous.status === "review") throw new Error(`Conservation hold on ${previous.id}`)
      const available = previous.clearance?.date ?? previous.inbound?.date
      if (available && available > outbound.date) {
        throw new Error(`Dispatch predates availability after ${previous.id}`)
      }
    }
    return this.#record("dispatched", { ...loan, status: "away", outbound })
  }

  receive(id, report) {
    const loan = this.#expect(id, "away")
    const inbound = inspection(report)
    if (inbound.date < loan.outbound.date) throw new Error("Return predates dispatch")
    const findings = compareInspections(loan.outbound, inbound)
    return this.#record("received", {
      ...loan,
      status: findings.needsReview ? "review" : "closed",
      inbound,
      findings,
    })
  }

  release(id, { date, conservator, decision }) {
    const loan = this.#expect(id, "review")
    const clearance = Object.freeze({
      date: calendarDate(date),
      conservator: required(conservator, "conservator"),
      decision: required(decision, "conservation decision"),
    })
    if (clearance.date < loan.inbound.date) throw new Error("Clearance predates return")
    return this.#record("released", { ...loan, status: "closed", clearance })
  }

  #expect(id, ...allowed) {
    const loan = this.get(id)
    if (!allowed.includes(loan.status)) {
      throw new Error(`${id} is ${loan.status}, expected ${allowed.join(" or ")}`)
    }
    return loan
  }

  #record(action, details) {
    const loan = Object.freeze(details)
    const sequence = this.#journal.length + 1
    this.#loans.set(loan.id, loan)
    this.#journal.push(Object.freeze({ sequence, action, loan }))
    return loan
  }
}

export async function* intake(registry, requests, { signal } = {}) {
  let position = 0
  for await (const request of requests) {
    signal?.throwIfAborted()
    position += 1
    let loan
    try {
      loan = registry.propose(request)
    } catch (error) {
      yield { position, error: error.message }
      continue
    }
    yield { position, loan, concerns: [...registry.concerns(loan.id)] }
  }
}
