import { rentalFee } from "./fees"

export const estimate = (days: number) => rentalFee(days)

export function collect(charge: () => number) {
  return charge()
}
