class Recorder {
  /** Create a recorder for the selected input. */
  constructor(private input: string, private gain: number) {}

  /** Get the gain for the active input. */
  level(input: string): number {
    return this.input === input ? this.gain : 0
  }
}
