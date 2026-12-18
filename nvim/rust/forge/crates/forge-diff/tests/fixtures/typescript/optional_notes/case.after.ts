interface StoredMemo {
  id: string
  notes: string
}

type MemoPatch = {
  id: string
  notes?: string
}

export function revise(saved: StoredMemo, patch: MemoPatch) {
  return { ...saved, ...patch }
}
