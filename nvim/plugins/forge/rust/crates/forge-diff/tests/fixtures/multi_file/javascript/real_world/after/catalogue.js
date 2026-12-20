const DAY = 86_400_000
const accessionPattern = /^[A-Z]{2,5}-\d{4}-\d{3}$/

export function required(value, field) {
  const text = typeof value === "string" ? value.trim().normalize("NFC") : ""
  if (!text) throw new TypeError(`Missing ${field}`)
  return text
}

export function calendarDate(value) {
  if (typeof value !== "string" || !/^\d{4}-\d{2}-\d{2}$/.test(value)) {
    throw new TypeError(`Expected a calendar date, received ${value}`)
  }

  const instant = new Date(`${value}T00:00:00Z`)
  if (!Number.isFinite(instant.getTime()) || instant.toISOString().slice(0, 10) !== value) {
    throw new RangeError(`Invalid calendar date ${value}`)
  }
  return value
}

export function daysBetween(first, last) {
  return (Date.parse(calendarDate(last)) - Date.parse(calendarDate(first))) / DAY
}

export function accessionNumber(value) {
  const number = required(value, "accession number").toUpperCase()
  if (!accessionPattern.test(number)) {
    throw new RangeError(`Invalid accession number ${number}`)
  }
  return number
}

export function artwork({ accession, title, artist, medium, gallery, valueCents }) {
  if (!Number.isSafeInteger(valueCents) || valueCents <= 0) {
    throw new RangeError("Insured value must be a positive amount in cents")
  }

  return Object.freeze({
    accession: accessionNumber(accession),
    title: required(title, "title"),
    artist: required(artist, "artist"),
    medium: required(medium, "medium"),
    gallery: required(gallery, "home gallery"),
    valueCents,
  })
}

export function institution({ code, name, city, contact, accreditedUntil }) {
  return Object.freeze({
    code: required(code, "institution code").toUpperCase(),
    name: required(name, "institution name"),
    city: required(city, "city"),
    contact: required(contact, "registrar"),
    accreditedUntil: calendarDate(accreditedUntil),
  })
}

export class Catalogue {
  #works = new Map()
  #partners = new Map()

  registerArtwork(details) {
    const record = artwork(details)
    if (this.#works.has(record.accession)) {
      throw new Error(`Duplicate accession ${record.accession}`)
    }
    this.#works.set(record.accession, record)
    return record
  }

  registerInstitution(details) {
    const record = institution(details)
    if (this.#partners.has(record.code)) {
      throw new Error(`Duplicate partner ${record.code}`)
    }
    this.#partners.set(record.code, record)
    return record
  }

  work(accession) {
    const record = this.#works.get(accessionNumber(accession))
    if (!record) throw new Error(`Unknown work ${accession}`)
    return record
  }

  partner(code) {
    const record = this.#partners.get(required(code, "institution code").toUpperCase())
    if (!record) throw new Error(`Unknown partner ${code}`)
    return record
  }

  *search(query, { gallery, medium } = {}) {
    const words = required(query, "search term").toLowerCase().split(/\s+/u)
    for (const work of this.#works.values()) {
      if (gallery && work.gallery !== gallery) continue
      if (medium && work.medium !== medium) continue
      const { title, artist, accession } = work
      const entry = [artist, title, accession].join(" ").toLowerCase()
      if (words.every(word => entry.includes(word))) yield work
    }
  }

  *galleries() {
    const groups = new Map()
    for (const work of this.#works.values()) {
      const members = groups.get(work.gallery) ?? []
      members.push(work)
      groups.set(work.gallery, members)
    }
    for (const [name, works] of groups) {
      yield { name, works, count: works.length }
    }
  }
}
