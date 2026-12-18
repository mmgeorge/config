type LineTotal = { sku: string; weight: number }

/** Allocate integer cents across order lines and preserve deterministic ties. */
export class CentAllocation {
  /** Allocate the total by weight, breaking ties by SKU so refunds can reproduce it. */
  static apportion(total: number, lines: LineTotal[]): Map<string, number> {
    const apportioned = new Map<string, number>()
    const weights = lines.reduce((sum, line) => sum + line.weight, 0)
    if (total === 0 || weights === 0) return apportioned

    const remainder = []
    let unassigned = total
    for (const line of lines) {
      const numerator = total * line.weight
      const share = Math.floor(numerator / weights)
      apportioned.set(line.sku, share)
      unassigned -= share
      remainder.push({ sku: line.sku, units: numerator % weights, share })
    }

    remainder.sort((left, right) => right.units - left.units || left.sku.localeCompare(right.sku))
    for (const { sku, share } of remainder) {
      if (unassigned === 0) break
      apportioned.set(sku, share + 1)
      unassigned -= 1
    }
    return apportioned
  }
}
