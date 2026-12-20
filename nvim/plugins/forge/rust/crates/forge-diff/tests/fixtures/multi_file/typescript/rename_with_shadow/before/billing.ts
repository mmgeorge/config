import { charge } from "./fees"

export const estimate = (days: number) => charge(days)

export function collect(charge: () => number) {
  return charge()
}
