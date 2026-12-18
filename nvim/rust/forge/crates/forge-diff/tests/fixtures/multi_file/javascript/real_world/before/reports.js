import { calendarDate, daysBetween } from "./catalogue.js"

export function makeDeskReport({ locale = "en-GB", currency = "EUR" } = {}) {
  const amount = new Intl.NumberFormat(locale, { style: "currency", currency })
  const dates = new Intl.DateTimeFormat(locale, { dateStyle: "medium", timeZone: "UTC" })
  const order = new Intl.Collator(locale, { numeric: true })

  function label({ work, borrower }) {
    return `${work.accession} · ${work.title} → ${borrower.name}`
  }

  function deadline({ window }) {
    return dates.format(new Date(window.end))
  }

  function* reminders(registry, today, horizon = 7) {
    calendarDate(today)
    const away = [...registry.loans({ status: "away" })]
    away.sort((left, right) => order.compare(left.window.end, right.window.end))
    for (const loan of away) {
      const remaining = daysBetween(today, loan.window.end)
      if (remaining > horizon) break
      const urgency = remaining < 0 ? "Overdue" : remaining === 0 ? "Due today" : "Upcoming"
      yield {
        id: loan.id,
        recipient: loan.borrower.contact,
        subject: `${urgency} · ${label(loan)}`,
        body: `Please confirm return arrangements for ${deadline(loan)}.`,
      }
    }
  }

  function* exposure(registry) {
    const byPartner = new Map()
    for (const { borrower, work } of registry.loans({ status: "away" })) {
      const group = byPartner.get(borrower.code) ?? { borrower, works: [], total: 0 }
      group.works.push(work)
      group.total += work.valueCents
      byPartner.set(borrower.code, group)
    }

    const groups = [...byPartner.values()]
    groups.sort((a, b) => order.compare(a.borrower.name, b.borrower.name))
    for (const { borrower, works, total } of groups) {
      const titles = works.map(({ title }) => title).sort(order.compare)
      yield {
        institution: borrower.name,
        city: borrower.city,
        titles,
        insured: amount.format(total / 100),
      }
    }
  }

  function* conservationQueue(registry) {
    for (const loan of registry.loans({ status: "review" })) {
      const { inbound, findings, work } = loan
      yield {
        id: loan.id,
        gallery: work.gallery,
        heading: `${work.title} · ${work.artist}`,
        received: dates.format(new Date(inbound.date)),
        examiner: inbound.examiner,
        observations: findings.added,
      }
    }
  }

  return Object.freeze({ label, reminders, exposure, conservationQueue })
}

export function* manifest(registry, partner) {
  const loans = [...registry.loans({ partner, status: "approved" })]
  loans.sort((left, right) => left.work.accession.localeCompare(right.work.accession))

  function label({ accession, title, medium }) {
    return `${accession} — ${title} (${medium})`
  }

  for (const { work, window, exhibition } of loans) {
    yield [label(work), exhibition, window.start, window.end]
  }
}

export async function* journalPages(events, pageSize = 25) {
  if (!Number.isSafeInteger(pageSize) || pageSize <= 0) {
    throw new RangeError("Page size must be a positive integer")
  }

  function page(rows) {
    return { after: rows.at(-1).sequence, rows }
  }

  let rows = []
  for await (const { sequence, action, loan } of events) {
    const { id, work, borrower } = loan
    rows.push({ sequence, action, id, accession: work.accession, partner: borrower.code })
    if (rows.length === pageSize) {
      yield page(rows)
      rows = []
    }
  }
  if (rows.length) yield page(rows)
}
