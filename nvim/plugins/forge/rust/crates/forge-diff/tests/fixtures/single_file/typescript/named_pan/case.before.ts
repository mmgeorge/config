/** Send stereo settings to a plugin. */
function balance(left: number, right: number): number {
  return left - right
}

const spread = balance(0.2, 0.8)
const center = 0.5
