function resolve(value: number): number
function resolve(value: string): number | null
/** Get a numeric cue position. */
function resolve(value: number | string): number | null {
  return Number(value)
}

const marker = resolve("12")
const count = resolve(12)
