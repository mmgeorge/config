const ports = [1, 2]

/** Get the sorted outputs. */
export function rear(): number[] {
  const active = ports.filter(port => port > 0)
  return active.sort()
}

/** Get the sorted outputs. */
export function front(): number[] {
  const active = ports.filter(port => port > 0)
  return active.sort()
}

export const channelCount = ports.length
