class Mixer {
  /** Get the left channel. */
  left(sample: number): number {
    return sample * 0.6
  }

  /** Get the right channel. */
  right(sample: number): number {
    return sample * 0.4
  }
}

const mixer = new Mixer()
const level = mixer.left(8) - mixer.right(2)
