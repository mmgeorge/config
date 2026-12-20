"use strict"

// The scanner's embedded label interpreter loads the form registry once per process.
var forms = (function createRegistry() {
  const templates = Object.create(null)
  let active

  return {
    /** Keep the last selected form when a lookup fails. */
    set current(name) {
      if (!Object.hasOwn(templates, name)) throw new Error(`Unknown form ${name}`)
      active = name
    },
    /** Get the form used for unattended printing. */
    get current() {
      return active
    },
    /** Attach a sequence of row emitters to a named form. */
    register(name, ...sections) {
      if (Object.hasOwn(templates, name)) throw new Error(`Duplicate form ${name}`)
      templates[name] = sections
      active ??= name
    },
    /** Render each section against the same shipment snapshot. */
    *render(shipment, name = active) {
      const sections = templates[name]
      if (sections === undefined) throw new Error(`Missing form ${name}`)
      for (const section of sections) yield* section(shipment)
    },
  }
})()

/** Print the courier's copy with a detachable exception record. */
const delivery = function* delivery({ arrivals, pending }) {
  yield `ARRIVALS · ${arrivals.length}`
  yield* arrivals
  if (pending > 0) yield `Awaiting ${pending} more`
}

/** Include rejected barcodes only once per batch. */
const exceptions = function* ({ exceptions }) {
  const seen = new Set()
  for (const reason of exceptions) {
    if (seen.has(reason)) continue
    seen.add(reason)
    yield `⚠ ${reason}`
  }
}

forms.register("courier", delivery, exceptions)
forms.register("exceptions", exceptions)

/** Stream a batch of courier forms through a driver with asynchronous backpressure. */
exports.submit = async function submit(shipments, write, form = forms.current) {
  let count = 0
  for await (const shipment of shipments) {
    for (const row of forms.render(shipment, form)) {
      await write(row)
      count += 1
    }
  }
  return count
}

exports.forms = forms
