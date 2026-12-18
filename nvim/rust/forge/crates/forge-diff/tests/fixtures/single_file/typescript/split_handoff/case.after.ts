type Parcel = { id: string, weight: number }

export function handoff(parcel: Parcel, depot: string, rate: number) {
  const label = printLabel(parcel, depot)
  const fee = calculateFee(parcel, rate)
  return { label, fee }
}

function printLabel(parcel: Parcel, depot: string) {
  const route = depot + "/" + parcel.id
  const label = route.toUpperCase()
  return label
}

function calculateFee(parcel: Parcel, rate: number) {
  const grams = Math.ceil(parcel.weight * 1000)
  const fee = grams * rate
  return fee
}
