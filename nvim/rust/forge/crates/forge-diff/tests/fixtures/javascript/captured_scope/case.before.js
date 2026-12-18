const rate = 0.75
const charge = parcel => parcel.weight * rate

export function quote(parcels, rate) {
  return parcels.map(charge)
}

export const baseRate = rate
