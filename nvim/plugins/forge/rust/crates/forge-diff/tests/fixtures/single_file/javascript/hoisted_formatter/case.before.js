function format(value) {
  return String(value)
}

export function columns(readings) {
  return readings.map(format)

  function format(value) {
    return value.toFixed(2)
  }
}

export const caption = format(3)
