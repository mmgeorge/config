function format(value) {
  return String(value)
}

export function columns(readings) {
  return readings.map(fixed)

  function fixed(value) {
    return value.toFixed(2)
  }
}

export const caption = format(3)
