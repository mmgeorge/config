type Pulse = { bpm: number }
const Tempo = { bpm: 96 }

/** Get the default loop length. */
function duration(tempo: Pulse = Tempo): number {
  return 240 / tempo.bpm
}
