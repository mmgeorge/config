/** Build a shipping label for the external printer. */
export function label(tracking: string) {
  return { code: tracking, copies: 2 }
}
