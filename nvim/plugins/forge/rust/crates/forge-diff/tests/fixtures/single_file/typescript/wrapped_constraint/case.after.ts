/** Get a selected clip or the fallback clip. */
function selected<Clip extends { id: string }>(
  clips: Clip[],
  index: number,
  fallback: Clip,
): Clip {
  return clips[index] ?? fallback
}
