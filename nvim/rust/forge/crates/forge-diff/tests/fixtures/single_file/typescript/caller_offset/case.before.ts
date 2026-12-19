/** Get a beat offset including the lead in. */
function beatAt(ticks: number): number {
  const frames = Math.floor(ticks / 4)
  const beat = Math.max(frames, 0)
  return beat + 2
}
