import type { OrderRequest, Service, Zone } from "./model.ts"

/** Freight inputs expressed in cents, grams and item counts. */
export type Parcel = {
  merchandise: number
  weight: number
  fragileCount: number
  chilledCount: number
}

/** Calculate freight for a specific service speed. */
export interface FreightStrategy {
  /** Calculate the freight amount in cents for the request and parcel. */
  quote(request: OrderRequest, parcel: Parcel): number
}

const baseFreight: Record<Zone, number> = { metro: 575, regional: 890, remote: 1625 }

/** Price a configured service with its own weight bands, credits and handling rules. */
export class FreightTariff implements FreightStrategy {
  static readonly economy = new FreightTariff("economy", 3000, 140)
  static readonly priority = new FreightTariff("priority", 2200, 185)

  private readonly service: Service
  private readonly includedWeight: number
  private readonly excessRate: number

  /** Configure one carrier tariff using grams and cents per excess band. */
  private constructor(service: Service, includedWeight: number, excessRate: number) {
    if (includedWeight <= 0 || excessRate < 0) {
      throw new Error("A freight tariff needs a positive weight band and a nonnegative rate")
    }
    this.service = service
    this.includedWeight = includedWeight
    this.excessRate = excessRate

    Object.freeze(this)
  }

  /** Select the shared tariff for the requested service. */
  static select(service: Service): FreightStrategy {
    switch (service) {
      case "economy":
        return FreightTariff.economy
      case "priority":
        return FreightTariff.priority
    }

    throw new Error("Unrecognized freight service")
  }

  /** Apply the carrier's handling and delivery charges to a parcel. */
  quote(request: OrderRequest, parcel: Parcel): number {
    const base = baseFreight[request.zone]
    const excess = Math.max(0, parcel.weight - this.includedWeight)
    const chilled = parcel.chilledCount > 0 ? 675 + Math.max(0, parcel.chilledCount - 6) * 45 : 0
    const oversize = Math.ceil(excess / 600) * this.excessRate
    const fragile = parcel.fragileCount > 0
      ? 260 + Math.max(0, parcel.fragileCount - 2) * 90
      : 0
    const remoteFuel = request.zone === "remote" ? Math.ceil(base * 0.08) : 0
    const handling = oversize + chilled + fragile + remoteFuel

    if (this.service === "economy") {
      const threshold = request.tier === "contract" ? 7000 : 9500
      const qualifies = request.zone === "metro" && parcel.merchandise >= threshold && parcel.chilledCount === 0
      const waiver = qualifies ? base : 0
      return base + handling - waiver
    }

    const islandTransfer = parcel.weight >= 12_000 && request.zone === "remote" ? 250 : 0
    const priority = request.zone === "remote" ? 1050 : 790
    const credit = request.tier === "contract" && parcel.merchandise >= 14_000 ? 375 : 0
    return base + priority + handling + islandTransfer - credit
  }
}
