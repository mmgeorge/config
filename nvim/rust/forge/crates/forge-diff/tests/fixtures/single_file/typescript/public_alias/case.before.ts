/** Build a shipping label for the external printer. */
export function label(code: string) {
  return { code, copies: 2 }
}
