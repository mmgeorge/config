import { calendarDate, daysBetween, required } from "./catalogue.js"

const standard = Object.freeze({
  days: 180,
  humidity: [40, 60],
  temperature: [16, 24],
  lux: 200,
})

const limitsByMedium = new Map([
  ["watercolour", { ...standard, days: 60, lux: 50 }],
  ["photograph", { ...standard, days: 90, humidity: [35, 50], lux: 50 }],
  ["textile", { ...standard, days: 120, humidity: [45, 55], lux: 50 }],
  ["oil", { ...standard, humidity: [45, 55], temperature: [18, 22] }],
])

export function loanWindow(start, end) {
  const duration = daysBetween(start, end) + 1
  if (duration < 1) throw new RangeError("Loan ends before it starts")
  return Object.freeze({ start, end, duration })
}

export function overlaps(left, right) {
  return left.start <= right.end && right.start <= left.end
}

export function displayConditions({ humidity, temperature, lux }) {
  for (const [quantity, reading] of Object.entries({ humidity, temperature, lux })) {
    if (!Number.isFinite(reading)) throw new TypeError(`Missing reading for ${quantity}`)
  }
  if (humidity < 0 || humidity > 100) throw new RangeError("Invalid relative humidity")
  if (lux < 0) throw new RangeError("Invalid light level")
  return Object.freeze({ humidity, temperature, lux })
}

export function* reviewConditions(work, window, conditions) {
  const limits = limitsByMedium.get(work.medium) ?? standard
  const { humidity, temperature, lux } = conditions
  const [minHumidity, maxHumidity] = limits.humidity
  const [minTemperature, maxTemperature] = limits.temperature

  if (window.duration > limits.days) {
    yield `${work.medium} display exceeds ${limits.days} days`
  }
  if (humidity < minHumidity || humidity > maxHumidity) {
    yield `Humidity ${humidity}% outside ${minHumidity}–${maxHumidity}%`
  }
  if (temperature < minTemperature || temperature > maxTemperature) {
    yield `Temperature ${temperature}°C outside ${minTemperature}–${maxTemperature}°C`
  }
  if (lux > limits.lux) {
    yield `Lighting ${lux} lx exceeds ${limits.lux} lx`
  }
}

export function inspection({ date, examiner, notes = "", damage = [] }) {
  if (!Array.isArray(damage)) throw new TypeError("Expected a list of damage observations")
  const observations = damage.map(item => required(item, "damage observation"))
  return Object.freeze({
    date: calendarDate(date),
    examiner: required(examiner, "examiner"),
    notes: notes.trim(),
    damage: Object.freeze([...new Set(observations)]),
  })
}

export function compareInspections(outbound, inbound) {
  const baseline = new Set(outbound.damage)
  const latest = new Set(inbound.damage)
  const added = inbound.damage.filter(note => !baseline.has(note))
  const absent = outbound.damage.filter(note => !latest.has(note))
  return Object.freeze({
    added: Object.freeze(added),
    absent: Object.freeze(absent),
    needsReview: added.length > 0,
  })
}
